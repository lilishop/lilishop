package cn.lili.timetask.dynamic;

import cn.hutool.core.util.StrUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.system.entity.dos.TimedTask;
import cn.lili.modules.system.service.TimedTaskService;
import cn.lili.timetask.dto.TimedTaskUpdateDTO;
import cn.lili.timetask.vo.TimedTaskVO;
import jakarta.annotation.PreDestroy;
import lombok.extern.slf4j.Slf4j;
import org.redisson.api.RBucket;
import org.redisson.api.RLock;
import org.redisson.api.RTopic;
import org.redisson.api.RedissonClient;
import org.redisson.client.codec.StringCodec;
import org.springframework.aop.support.AopUtils;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.boot.context.event.ApplicationReadyEvent;
import org.springframework.context.ApplicationContext;
import org.springframework.context.event.EventListener;
import org.springframework.scheduling.concurrent.ThreadPoolTaskScheduler;
import org.springframework.scheduling.support.CronExpression;
import org.springframework.scheduling.support.CronTrigger;
import org.springframework.stereotype.Component;

import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.time.Duration;
import java.time.LocalDateTime;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ScheduledFuture;
import java.util.stream.Collectors;

/**
 * 动态定时任务调度管理器（纯数据库表驱动，支持多副本分布式互斥与配置同步）
 * <p>
 * 1. 从数据库 {@code li_timed_task} 表加载任务配置，通过 Bean 与方法名反射动态挂载调度；<br>
 * 2. 任务执行通过 Redisson 分布式锁（看门狗自动续期）实现跨节点与同节点互斥，
 *    并对定时调度增加防 NTP 时钟漂移冷却窗，避免短任务在多副本下同一周期重复执行；<br>
 * 3. 任务变更通过 Redisson {@code RTopic} Pub/Sub 广播到其余副本实时重挂或取消调度，
 *    并在定时触发前复核数据库启停状态作为广播兜底。
 *
 * @author Bulbasaur
 * @since 2026-10-29
 */
@Slf4j
@Component
public class DynamicTaskManager {

    /** 跨节点同步消息分隔符（格式：sourceNodeId|taskId） */
    private static final String SYNC_MESSAGE_DELIMITER = "|";

    /** 动态定时任务调度线程池 */
    private final ThreadPoolTaskScheduler taskScheduler;
    /** 定时任务配置服务 */
    private final TimedTaskService timedTaskService;
    /** Spring 应用上下文（按 Bean 名解析任务执行器） */
    private final ApplicationContext applicationContext;
    /** Redisson 客户端（分布式互斥锁、防漂移冷却窗与跨节点 Pub/Sub 广播） */
    private final RedissonClient redissonClient;
    /** 动态定时任务调度与多副本协同配置 */
    private final DynamicTaskProperties properties;

    /** 当前运行节点唯一标识（用于过滤自身发出的 Pub/Sub 同步消息及标记冷却窗占用方） */
    private final String nodeId = UUID.randomUUID().toString();

    /** 任务执行体缓存 (key: taskId) */
    private final Map<String, Runnable> taskRunnableMap = new ConcurrentHashMap<>();

    /** 正在运行的任务调度 Future (key: taskId) */
    private final Map<String, ScheduledFuture<?>> futureMap = new ConcurrentHashMap<>();

    /** 已注册的跨节点同步 Topic 监听器 ID */
    private volatile Integer syncListenerId;

    /**
     * 构造动态定时任务调度管理器。
     *
     * @param taskScheduler      动态定时任务调度线程池
     * @param timedTaskService   定时任务配置服务
     * @param applicationContext Spring 应用上下文
     * @param redissonClient     Redisson 客户端
     * @param properties         动态定时任务配置属性
     */
    public DynamicTaskManager(
            @Qualifier("dynamicThreadPoolTaskScheduler") ThreadPoolTaskScheduler taskScheduler,
            TimedTaskService timedTaskService,
            ApplicationContext applicationContext,
            RedissonClient redissonClient,
            DynamicTaskProperties properties) {
        this.taskScheduler = taskScheduler;
        this.timedTaskService = timedTaskService;
        this.applicationContext = applicationContext;
        this.redissonClient = redissonClient;
        this.properties = properties != null ? properties : new DynamicTaskProperties();
    }

    /**
     * 容器就绪后，从数据库 li_timed_task 表加载任务并挂载本地调度，同时订阅跨节点配置同步广播。
     * 当 {@code lili.timetask.enabled=false} 时跳过本地调度挂载，仅保留管理查询、手动触发与广播能力。
     */
    @EventListener(ApplicationReadyEvent.class)
    public synchronized void init() {
        if (!properties.isEnabled()) {
            log.info("当前节点已关闭动态定时任务本地调度（lili.timetask.enabled=false），跳过调度注册");
            return;
        }

        log.debug("开始从数据库 li_timed_task 表加载定时任务...");
        try {
            List<TimedTask> taskList = timedTaskService.list();
            if (taskList == null || taskList.isEmpty()) {
                log.warn("定时任务表 [li_timed_task] 为空，请先执行 SQL 初始化任务数据");
            } else {
                for (TimedTask task : taskList) {
                    Runnable runnable = resolveRunnable(task.getBeanName(), task.getMethodName());
                    if (runnable != null) {
                        taskRunnableMap.put(task.getId(), runnable);
                        if (Boolean.TRUE.equals(task.getStatus())) {
                            scheduleTask(task.getId(), task.getCron());
                        }
                    } else {
                        log.error("定时任务 [{}] 解析执行体失败: beanName={}, methodName={}",
                                task.getId(), task.getBeanName(), task.getMethodName());
                    }
                }
                log.debug("动态定时任务加载完成，数据库共 {} 个任务，已启动 {} 个任务调度",
                        taskList.size(), futureMap.size());
            }
        } catch (Exception e) {
            log.error("初始化定时任务失败，请检查数据库表 li_timed_task 是否已正确创建", e);
        }

        subscribeSyncTopic();
    }

    /**
     * 容器销毁前取消本机全部任务调度并解绑 Redis 同步监听器，保障优雅停机。
     */
    @PreDestroy
    public synchronized void destroy() {
        unsubscribeSyncTopic();
        for (String taskId : new ArrayList<>(futureMap.keySet())) {
            cancelScheduledFuture(taskId);
        }
    }

    /**
     * 统一执行任务入口（包含状态复核、Redisson 分布式互斥锁、定时冷却窗、计时与执行记录入库）。
     * <ul>
     *   <li>定时触发若发现任务已停用或已删除，自动取消本机调度并跳过，作为 Pub/Sub 失联兜底；</li>
     *   <li>使用不带固定租期的 {@code tryLock()} 启用 Redisson 看门狗自动续期，避免长任务锁提前失效；</li>
     *   <li>定时触发额外校验防时钟漂移冷却窗；手动触发跳过冷却窗但仍受分布式互斥锁约束。</li>
     * </ul>
     *
     * @param taskId   任务 ID
     * @param isManual 是否由管理端手动触发
     */
    public void executeTask(String taskId, boolean isManual) {
        TimedTask task = timedTaskService.getById(taskId);
        if (task == null) {
            if (!isManual) {
                cancelScheduledFuture(taskId);
                log.warn("定时任务 [{}] 已从数据库删除，自动取消本机调度", taskId);
                return;
            }
            throw new ServiceException(ResultCode.ERROR, "任务不存在: " + taskId);
        }

        if (!isManual && !Boolean.TRUE.equals(task.getStatus())) {
            cancelScheduledFuture(taskId);
            log.info("定时任务 [{}] 已在数据库中停用，跳过本次定时调度并取消本机调度", taskId);
            return;
        }

        Runnable runnable = ensureTaskRunnable(task);
        if (runnable == null) {
            throw new ServiceException(ResultCode.ERROR, "未找到任务执行体: " + taskId);
        }

        RLock lock = redissonClient.getLock(properties.getLockKeyPrefix() + taskId);
        if (!lock.tryLock()) {
            log.warn("任务 [{}] 正在其他节点或线程执行中，本次执行跳过 (是否手动: {})", taskId, isManual);
            if (isManual) {
                throw new ServiceException(ResultCode.ERROR, "任务正在执行中，请勿重复触发");
            }
            return;
        }

        boolean executed = false;
        long startTime = 0L;
        boolean success = true;
        String errorMessage = null;
        try {
            if (!isManual && !tryClaimScheduledCooldown(task)) {
                return;
            }

            executed = true;
            startTime = System.currentTimeMillis();
            log.info("开始执行定时任务 [{} - {}]，触发方式: {}，节点: {}",
                    task.getId(), task.getTaskName(), isManual ? "手动触发" : "定时调度", nodeId);
            runnable.run();
            log.info("定时任务 [{} - {}] 执行成功，耗时 {} ms",
                    task.getId(), task.getTaskName(), System.currentTimeMillis() - startTime);
        } catch (Throwable e) {
            success = false;
            errorMessage = e.getMessage() != null ? e.getMessage() : e.toString();
            log.error("定时任务 [{} - {}] 执行失败: {}", task.getId(), task.getTaskName(), errorMessage, e);
            if (isManual) {
                throw new ServiceException(ResultCode.ERROR, "任务执行失败: " + errorMessage);
            }
        } finally {
            if (executed) {
                long cost = System.currentTimeMillis() - startTime;
                updateTaskExecutionStatus(taskId, success, cost, errorMessage);
            }
            unlockQuietly(lock, taskId);
        }
    }

    /**
     * 获取数据库所有任务列表。
     *
     * @return 任务视图列表
     */
    public List<TimedTaskVO> getTaskList() {
        List<TimedTask> list = timedTaskService.list();
        if (list == null) {
            return Collections.emptyList();
        }
        return list.stream().map(this::toVO).collect(Collectors.toList());
    }

    /**
     * 修改任务（Cron 表达式、启用状态），持久化后更新本机调度并通过 Redis Pub/Sub 广播给集群其余副本。
     *
     * @param dto 任务更新参数
     */
    public synchronized void updateTask(TimedTaskUpdateDTO dto) {
        TimedTask task = timedTaskService.getById(dto.getId());
        if (task == null) {
            throw new ServiceException(ResultCode.ERROR, "未知任务ID: " + dto.getId());
        }

        if (StrUtil.isNotBlank(dto.getCron())) {
            String newCron = dto.getCron().trim();
            if (!CronExpression.isValidExpression(newCron)) {
                throw new ServiceException(ResultCode.ERROR, "Cron表达式无效: " + newCron);
            }
            task.setCron(newCron);
        }

        if (dto.getStatus() != null) {
            task.setStatus(dto.getStatus());
        }

        timedTaskService.updateById(task);

        if (properties.isEnabled()) {
            applyTaskSchedule(task);
        }

        publishTaskSync(task.getId());
    }

    /**
     * 手动触发指定任务。
     *
     * @param taskId 任务 ID
     */
    public void triggerTask(String taskId) {
        executeTask(taskId, true);
    }

    /**
     * 注册任务执行体（主要供单元测试直接注入 Mock 执行体）。
     *
     * @param taskId   任务 ID
     * @param runnable 任务执行体
     */
    public void registerTaskRunnableForTest(String taskId, Runnable runnable) {
        taskRunnableMap.put(taskId, runnable);
    }

    /**
     * 订阅跨节点动态任务同步 Topic；单节点或 Redis 暂不可用时仅告警不阻断应用启动。
     */
    private void subscribeSyncTopic() {
        if (syncListenerId != null || StrUtil.isBlank(properties.getSyncTopic())) {
            return;
        }
        try {
            RTopic topic = redissonClient.getTopic(properties.getSyncTopic(), StringCodec.INSTANCE);
            if (topic == null) {
                log.warn("未获取到动态任务同步 Topic [{}]，跳过跨节点广播订阅", properties.getSyncTopic());
                return;
            }
            syncListenerId = topic.addListener(String.class, (channel, payload) -> handleSyncMessage(payload));
            log.info("已订阅动态定时任务跨节点同步通道 [{}]，当前节点: {}", properties.getSyncTopic(), nodeId);
        } catch (Exception e) {
            log.error("订阅动态定时任务同步通道 [{}] 失败，多副本变更同步将降级为执行前查库兜底",
                    properties.getSyncTopic(), e);
        }
    }

    /**
     * 解绑跨节点动态任务同步 Topic 监听器。
     */
    private void unsubscribeSyncTopic() {
        Integer listenerId = syncListenerId;
        if (listenerId == null || StrUtil.isBlank(properties.getSyncTopic())) {
            return;
        }
        syncListenerId = null;
        try {
            RTopic topic = redissonClient.getTopic(properties.getSyncTopic(), StringCodec.INSTANCE);
            if (topic != null) {
                topic.removeListener(listenerId);
            }
        } catch (Exception e) {
            log.warn("解绑动态定时任务同步通道 [{}] 监听器失败", properties.getSyncTopic(), e);
        }
    }

    /**
     * 向集群其余副本广播指定任务的配置变更事件。
     *
     * @param taskId 发生变更的任务 ID
     */
    private void publishTaskSync(String taskId) {
        if (StrUtil.isBlank(properties.getSyncTopic()) || StrUtil.isBlank(taskId)) {
            return;
        }
        try {
            RTopic topic = redissonClient.getTopic(properties.getSyncTopic(), StringCodec.INSTANCE);
            if (topic != null) {
                topic.publish(nodeId + SYNC_MESSAGE_DELIMITER + taskId);
            }
        } catch (Exception e) {
            log.warn("广播动态定时任务 [{}] 变更失败，其余节点将在下次触发前通过数据库状态兜底", taskId, e);
        }
    }

    /**
     * 处理来自其他副本的任务配置同步消息，忽略本机自发消息并按数据库最新状态重挂或取消调度。
     *
     * @param payload 同步消息载荷（格式：sourceNodeId|taskId）
     */
    private synchronized void handleSyncMessage(String payload) {
        if (!properties.isEnabled() || StrUtil.isBlank(payload)) {
            return;
        }
        int sepIndex = payload.indexOf(SYNC_MESSAGE_DELIMITER);
        if (sepIndex <= 0 || sepIndex >= payload.length() - 1) {
            log.warn("收到格式异常的动态任务同步消息，已忽略: {}", payload);
            return;
        }
        String sourceNodeId = payload.substring(0, sepIndex);
        String taskId = payload.substring(sepIndex + 1);
        if (nodeId.equals(sourceNodeId)) {
            return;
        }

        try {
            TimedTask latest = timedTaskService.getById(taskId);
            if (latest == null) {
                cancelScheduledFuture(taskId);
                log.info("收到节点 [{}] 同步：任务 [{}] 已不存在，已取消本机调度", sourceNodeId, taskId);
                return;
            }
            applyTaskSchedule(latest);
            log.info("收到节点 [{}] 同步：已刷新任务 [{}] 本机调度（status={}, cron={}）",
                    sourceNodeId, taskId, latest.getStatus(), latest.getCron());
        } catch (Exception e) {
            log.error("处理节点 [{}] 同步任务 [{}] 失败", sourceNodeId, taskId, e);
        }
    }

    /**
     * 按任务最新数据库状态重新挂载或取消本机调度。
     *
     * @param task 最新任务配置
     */
    private void applyTaskSchedule(TimedTask task) {
        if (Boolean.TRUE.equals(task.getStatus())) {
            ensureTaskRunnable(task);
            scheduleTask(task.getId(), task.getCron());
        } else {
            cancelScheduledFuture(task.getId());
        }
    }

    /**
     * 尝试占位定时调度防时钟漂移冷却窗，避免短任务在多副本间因 NTP 误差于同一周期重复执行。
     *
     * @param task 任务配置
     * @return {@code true} 表示成功获得本周期执行权，{@code false} 表示其他副本刚完成本周期执行应跳过
     */
    private boolean tryClaimScheduledCooldown(TimedTask task) {
        long effectiveCooldown = computeEffectiveCooldownSeconds(task.getCron(), properties.getCooldownSeconds());
        if (effectiveCooldown <= 0L) {
            return true;
        }
        RBucket<String> bucket = redissonClient.getBucket(
                properties.getCooldownKeyPrefix() + task.getId(),
                StringCodec.INSTANCE);
        if (bucket == null) {
            return true;
        }
        boolean claimed = bucket.setIfAbsent(nodeId, Duration.ofSeconds(effectiveCooldown));
        if (!claimed) {
            log.info("定时任务 [{}] 处于多副本防漂移冷却窗内（{}s），本次定时触发跳过",
                    task.getId(), effectiveCooldown);
        }
        return claimed;
    }

    /**
     * 计算任务实际生效的冷却窗秒数：不超过配置上限，同时严格小于相邻两次 Cron 触发间隔，避免高频任务漏跑。
     *
     * @param cron               Cron 表达式
     * @param configuredSeconds  全局配置的冷却秒数
     * @return 生效的冷却秒数；小于等于 0 表示不启用冷却窗
     */
    private long computeEffectiveCooldownSeconds(String cron, long configuredSeconds) {
        if (configuredSeconds <= 0L) {
            return 0L;
        }
        if (StrUtil.isBlank(cron) || !CronExpression.isValidExpression(cron)) {
            return configuredSeconds;
        }
        try {
            CronExpression expression = CronExpression.parse(cron);
            LocalDateTime first = expression.next(LocalDateTime.now());
            if (first == null) {
                return configuredSeconds;
            }
            LocalDateTime second = expression.next(first);
            if (second == null) {
                return configuredSeconds;
            }
            long intervalSeconds = Duration.between(first, second).getSeconds();
            if (intervalSeconds <= 1L) {
                return 0L;
            }
            return Math.min(configuredSeconds, intervalSeconds - 1L);
        } catch (Exception e) {
            return configuredSeconds;
        }
    }

    /**
     * 安全释放当前线程持有的分布式锁，避免解锁异常覆盖业务异常或引发非法状态异常。
     *
     * @param lock   Redisson 分布式锁
     * @param taskId 任务 ID
     */
    private void unlockQuietly(RLock lock, String taskId) {
        try {
            if (lock != null && lock.isHeldByCurrentThread()) {
                lock.unlock();
            }
        } catch (Exception e) {
            log.warn("释放定时任务 [{}] 分布式锁失败", taskId, e);
        }
    }

    /**
     * 获取或懒加载指定任务的可执行体并缓存。
     *
     * @param task 任务实体
     * @return 任务执行体；解析失败返回 {@code null}
     */
    private Runnable ensureTaskRunnable(TimedTask task) {
        Runnable runnable = taskRunnableMap.get(task.getId());
        if (runnable != null) {
            return runnable;
        }
        runnable = resolveRunnable(task.getBeanName(), task.getMethodName());
        if (runnable != null) {
            taskRunnableMap.put(task.getId(), runnable);
        }
        return runnable;
    }

    /**
     * 根据 beanName 与 methodName 反射解析可执行体。
     *
     * @param beanName   Spring Bean 名称或简单类名
     * @param methodName 无参方法名（为空时默认 execute）
     * @return 可执行体，解析失败返回 {@code null}
     */
    private Runnable resolveRunnable(String beanName, String methodName) {
        if (StrUtil.isBlank(beanName)) {
            return null;
        }
        String finalMethodName = StrUtil.isNotBlank(methodName) ? methodName.trim() : "execute";

        Object bean = findBean(beanName.trim());
        if (bean == null) {
            log.warn("Spring 容器中未找到对应的 Bean: {}", beanName);
            return null;
        }

        try {
            Class<?> targetClass = AopUtils.getTargetClass(bean);
            Method method = targetClass.getMethod(finalMethodName);
            method.setAccessible(true);
            return () -> {
                try {
                    method.invoke(bean);
                } catch (InvocationTargetException ite) {
                    Throwable target = ite.getTargetException() != null ? ite.getTargetException() : ite;
                    throw new RuntimeException(target.getMessage(), target);
                } catch (Exception e) {
                    throw new RuntimeException(e.getMessage(), e);
                }
            };
        } catch (NoSuchMethodException e) {
            log.error("类 [{}] 中未找到无参方法 [{}]", bean.getClass().getName(), finalMethodName);
            return null;
        }
    }

    /**
     * 查找 Spring 容器中的 Bean（支持精确名称、首字母小写名称及简单类名模糊匹配）。
     *
     * @param name Bean 名称或类名
     * @return Bean 实例，未找到返回 {@code null}
     */
    private Object findBean(String name) {
        if (applicationContext.containsBean(name)) {
            return applicationContext.getBean(name);
        }
        String lowerFirst = StrUtil.lowerFirst(name);
        if (applicationContext.containsBean(lowerFirst)) {
            return applicationContext.getBean(lowerFirst);
        }
        Map<String, Object> allBeans = applicationContext.getBeansOfType(Object.class);
        for (Object bean : allBeans.values()) {
            if (AopUtils.getTargetClass(bean).getSimpleName().equalsIgnoreCase(name)) {
                return bean;
            }
        }
        return null;
    }

    /**
     * 挂载单个任务调度（先取消已有调度，避免重复注册）。
     *
     * @param taskId 任务 ID
     * @param cron   Cron 表达式
     * @return 是否挂载成功
     */
    private synchronized boolean scheduleTask(String taskId, String cron) {
        cancelScheduledFuture(taskId);

        Runnable runnable = taskRunnableMap.get(taskId);
        if (runnable == null) {
            log.warn("无法启动调度，任务 [{}] 尚未解析到可执行代码", taskId);
            return false;
        }

        try {
            if (!CronExpression.isValidExpression(cron)) {
                log.error("任务 [{}] 的 Cron 表达式无效: {}", taskId, cron);
                return false;
            }

            ScheduledFuture<?> future = taskScheduler.schedule(
                    () -> executeTask(taskId, false),
                    new CronTrigger(cron)
            );
            if (future != null) {
                futureMap.put(taskId, future);
            }
            log.debug("定时任务 [{}] 注册调度成功，Cron: {}", taskId, cron);
            return true;
        } catch (Exception e) {
            log.error("注册任务调度失败 [{}] - {}", taskId, cron, e);
            return false;
        }
    }

    /**
     * 取消已有调度。
     *
     * @param taskId 任务 ID
     */
    private synchronized void cancelScheduledFuture(String taskId) {
        ScheduledFuture<?> future = futureMap.remove(taskId);
        if (future != null && !future.isCancelled()) {
            future.cancel(false);
            log.debug("定时任务 [{}] 调度已停止", taskId);
        }
    }

    /**
     * 更新数据库最近一次执行状态与耗时。
     *
     * @param taskId       任务 ID
     * @param success      是否执行成功
     * @param cost         耗时（毫秒）
     * @param errorMessage 失败错误信息
     */
    private void updateTaskExecutionStatus(String taskId, boolean success, long cost, String errorMessage) {
        try {
            TimedTask update = new TimedTask();
            update.setId(taskId);
            update.setLastExecTime(new Date());
            update.setLastExecStatus(success ? 1 : 0);
            update.setLastExecCost(cost);
            update.setLastExecError(errorMessage);
            timedTaskService.updateById(update);
        } catch (Exception e) {
            log.error("更新定时任务 [{}] 执行记录入库失败", taskId, e);
        }
    }

    /**
     * 将数据库实体转换为管理端视图对象。
     *
     * @param task 任务实体
     * @return 任务 VO
     */
    private TimedTaskVO toVO(TimedTask task) {
        return TimedTaskVO.builder()
                .id(task.getId())
                .name(task.getTaskName())
                .group(task.getGroupName())
                .description(task.getDescription())
                .beanName(task.getBeanName())
                .methodName(task.getMethodName())
                .cron(task.getCron())
                .status(task.getStatus())
                .lastExecTime(task.getLastExecTime())
                .lastExecStatus(task.getLastExecStatus())
                .lastExecCost(task.getLastExecCost())
                .lastExecError(task.getLastExecError())
                .build();
    }
}
