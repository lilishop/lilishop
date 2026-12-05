package cn.lili.timetask.dynamic;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.system.entity.dos.TimedTask;
import cn.lili.modules.system.service.TimedTaskService;
import cn.lili.timetask.dto.TimedTaskUpdateDTO;
import cn.lili.timetask.vo.TimedTaskVO;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.redisson.api.RBucket;
import org.redisson.api.RLock;
import org.redisson.api.RTopic;
import org.redisson.api.RedissonClient;
import org.redisson.api.listener.MessageListener;
import org.redisson.client.codec.StringCodec;
import org.springframework.context.ApplicationContext;
import org.springframework.scheduling.concurrent.ThreadPoolTaskScheduler;
import org.springframework.scheduling.support.CronTrigger;

import java.time.Duration;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 动态定时任务管理器单元测试（覆盖分布式锁、冷却窗、跨节点 Pub/Sub 同步与启停兜底）。
 *
 * @author Bulbasaur
 * @since 2026-10-29
 */
@ExtendWith(MockitoExtension.class)
class DynamicTaskManagerTest {

    @Mock
    private ThreadPoolTaskScheduler taskScheduler;

    @Mock
    private TimedTaskService timedTaskService;

    @Mock
    private ApplicationContext applicationContext;

    @Mock
    private RedissonClient redissonClient;

    @Mock
    private RLock rLock;

    @Mock
    private RBucket<String> cooldownBucket;

    @Mock
    private RTopic syncTopic;

    private DynamicTaskProperties properties;

    private DynamicTaskManager dynamicTaskManager;

    /**
     * 初始化当前用例的模拟依赖及默认调度配置。
     */
    @BeforeEach
    void setUp() {
        properties = new DynamicTaskProperties();
        dynamicTaskManager = new DynamicTaskManager(
                taskScheduler,
                timedTaskService,
                applicationContext,
                redissonClient,
                properties
        );

        lenient().when(redissonClient.getLock(anyString())).thenReturn(rLock);
        lenient().when(rLock.tryLock()).thenReturn(true);
        lenient().when(rLock.isHeldByCurrentThread()).thenReturn(true);
        lenient().doReturn(cooldownBucket).when(redissonClient).getBucket(anyString(), eq(StringCodec.INSTANCE));
        lenient().when(cooldownBucket.setIfAbsent(anyString(), any(Duration.class))).thenReturn(true);
        lenient().when(redissonClient.getTopic(eq(properties.getSyncTopic()), eq(StringCodec.INSTANCE)))
                .thenReturn(syncTopic);
        lenient().when(syncTopic.addListener(eq(String.class), any())).thenReturn(1001);
    }

    /**
     * 验证动态任务列表查询结果。
     */
    @Test
    void testGetTaskList() {
        TimedTask task = TimedTask.builder()
                .id("TEST_TASK")
                .taskName("测试任务")
                .groupName("测试分组")
                .cron("0 0/5 * * * ?")
                .status(true)
                .build();
        when(timedTaskService.list()).thenReturn(Collections.singletonList(task));

        List<TimedTaskVO> list = dynamicTaskManager.getTaskList();
        assertNotNull(list);
        assertEquals(1, list.size());
        assertEquals("TEST_TASK", list.get(0).getId());
        assertEquals("测试任务", list.get(0).getName());
    }

    /**
     * 验证手动触发指定动态任务时获取分布式锁、不受定时冷却窗阻塞并正常释放锁。
     */
    @Test
    void testTriggerTask() {
        TimedTask task = TimedTask.builder()
                .id("TEST_TASK")
                .taskName("测试任务")
                .cron("0 0/5 * * * ?")
                .status(true)
                .build();
        when(timedTaskService.getById("TEST_TASK")).thenReturn(task);

        AtomicInteger count = new AtomicInteger(0);
        dynamicTaskManager.registerTaskRunnableForTest("TEST_TASK", count::incrementAndGet);

        dynamicTaskManager.triggerTask("TEST_TASK");
        assertEquals(1, count.get());
        verify(redissonClient).getLock("lili:timetask:lock:TEST_TASK");
        verify(rLock).tryLock();
        verify(rLock).unlock();
        verify(cooldownBucket, never()).setIfAbsent(anyString(), any(Duration.class));
        verify(timedTaskService, atLeastOnce()).updateById(any(TimedTask.class));
    }

    /**
     * 验证多副本下分布式锁被占用时，定时调度静默跳过且不写执行记录，手动触发则抛出异常。
     */
    @Test
    void testExecuteTaskSkipsOrThrowsWhenDistributedLockHeldByAnotherReplica() {
        TimedTask task = TimedTask.builder()
                .id("SETTLE_TASK")
                .taskName("日结任务")
                .cron("0 0 1 * * ?")
                .status(true)
                .build();
        when(timedTaskService.getById("SETTLE_TASK")).thenReturn(task);
        when(rLock.tryLock()).thenReturn(false);

        AtomicInteger count = new AtomicInteger(0);
        dynamicTaskManager.registerTaskRunnableForTest("SETTLE_TASK", count::incrementAndGet);

        dynamicTaskManager.executeTask("SETTLE_TASK", false);
        assertEquals(0, count.get());
        verify(timedTaskService, never()).updateById(any(TimedTask.class));
        verify(rLock, never()).unlock();

        assertThrows(ServiceException.class, () -> dynamicTaskManager.triggerTask("SETTLE_TASK"));
        assertEquals(0, count.get());
    }

    /**
     * 验证短任务触发防时钟漂移冷却窗时，定时调度跳过执行且安全释放分布式锁，不覆盖上次执行状态。
     */
    @Test
    void testScheduledExecutionSkippedDuringCooldownWindow() {
        TimedTask task = TimedTask.builder()
                .id("FAST_TASK")
                .taskName("短耗时任务")
                .cron("0 * * * * ?")
                .status(true)
                .build();
        when(timedTaskService.getById("FAST_TASK")).thenReturn(task);
        when(cooldownBucket.setIfAbsent(anyString(), eq(Duration.ofSeconds(3)))).thenReturn(false);

        AtomicInteger count = new AtomicInteger(0);
        dynamicTaskManager.registerTaskRunnableForTest("FAST_TASK", count::incrementAndGet);

        dynamicTaskManager.executeTask("FAST_TASK", false);
        assertEquals(0, count.get());
        verify(rLock).unlock();
        verify(timedTaskService, never()).updateById(any(TimedTask.class));
    }

    /**
     * 验证数据库已停用的任务在定时调度触发时自动取消本机 Future 并跳过执行（Pub/Sub 失联兜底）。
     */
    @Test
    void testDisabledTaskSelfCancelsOnScheduledRun() {
        TimedTask enabledTask = TimedTask.builder()
                .id("ORDER_CANCEL")
                .taskName("自动取消订单")
                .cron("0 * * * * ?")
                .status(true)
                .build();
        TimedTask disabledTask = TimedTask.builder()
                .id("ORDER_CANCEL")
                .taskName("自动取消订单")
                .cron("0 * * * * ?")
                .status(false)
                .build();
        ScheduledFuture<?> future = mock(ScheduledFuture.class);
        doReturn(future).when(taskScheduler).schedule(any(Runnable.class), any(CronTrigger.class));
        when(timedTaskService.getById("ORDER_CANCEL")).thenReturn(enabledTask, disabledTask);

        AtomicInteger count = new AtomicInteger(0);
        dynamicTaskManager.registerTaskRunnableForTest("ORDER_CANCEL", count::incrementAndGet);

        TimedTaskUpdateDTO enableDto = new TimedTaskUpdateDTO();
        enableDto.setId("ORDER_CANCEL");
        enableDto.setStatus(true);
        dynamicTaskManager.updateTask(enableDto);

        dynamicTaskManager.executeTask("ORDER_CANCEL", false);

        assertEquals(0, count.get());
        verify(future).cancel(false);
        verify(redissonClient, never()).getLock("lili:timetask:lock:ORDER_CANCEL");
    }

    /**
     * 验证修改动态任务时拒绝非法 Cron 表达式且不触发广播。
     */
    @Test
    void testUpdateTaskInvalidCron() {
        TimedTask task = TimedTask.builder()
                .id("TEST_TASK")
                .taskName("测试任务")
                .cron("0 0/5 * * * ?")
                .status(true)
                .build();
        when(timedTaskService.getById("TEST_TASK")).thenReturn(task);

        TimedTaskUpdateDTO dto = new TimedTaskUpdateDTO();
        dto.setId("TEST_TASK");
        dto.setCron("invalid cron");

        assertThrows(ServiceException.class, () -> dynamicTaskManager.updateTask(dto));
        verify(syncTopic, never()).publish(any());
    }

    /**
     * 验证修改动态任务时持久化配置、重挂本机调度并通过 Redisson Topic 广播变更。
     */
    @Test
    void testUpdateTaskValidCronAndPublishesSyncEvent() {
        TimedTask task = TimedTask.builder()
                .id("TEST_TASK")
                .taskName("测试任务")
                .cron("0 0/5 * * * ?")
                .status(true)
                .build();
        when(timedTaskService.getById("TEST_TASK")).thenReturn(task);
        doReturn(mock(ScheduledFuture.class)).when(taskScheduler).schedule(any(Runnable.class), any(CronTrigger.class));

        dynamicTaskManager.registerTaskRunnableForTest("TEST_TASK", () -> {});

        TimedTaskUpdateDTO dto = new TimedTaskUpdateDTO();
        dto.setId("TEST_TASK");
        dto.setCron("0 0 12 * * ?");
        dto.setStatus(true);

        dynamicTaskManager.updateTask(dto);

        verify(timedTaskService, atLeastOnce()).updateById(task);
        verify(taskScheduler, atLeastOnce()).schedule(any(Runnable.class), any(CronTrigger.class));
        ArgumentCaptor<String> payloadCaptor = ArgumentCaptor.forClass(String.class);
        verify(syncTopic).publish(payloadCaptor.capture());
        assertTrue(payloadCaptor.getValue().endsWith("|TEST_TASK"));
    }

    /**
     * 验证收到远端节点广播后实时重挂/停用本机调度，忽略本机自发消息，且停机时解绑监听器并取消任务。
     */
    @Test
    @SuppressWarnings("unchecked")
    void testRemoteSyncUpdatesLocalScheduleAndDestroyCleansUp() {
        when(timedTaskService.list()).thenReturn(Collections.emptyList());
        ScheduledFuture<?> firstFuture = mock(ScheduledFuture.class);
        doReturn(firstFuture).when(taskScheduler).schedule(any(Runnable.class), any(CronTrigger.class));

        dynamicTaskManager.registerTaskRunnableForTest("SYNC_TASK", () -> {});
        dynamicTaskManager.init();

        ArgumentCaptor<MessageListener<String>> listenerCaptor = ArgumentCaptor.forClass(MessageListener.class);
        verify(syncTopic).addListener(eq(String.class), listenerCaptor.capture());
        MessageListener<String> listener = listenerCaptor.getValue();

        TimedTask enabled = TimedTask.builder()
                .id("SYNC_TASK")
                .taskName("同步任务")
                .cron("0 0/10 * * * ?")
                .status(true)
                .build();
        when(timedTaskService.getById("SYNC_TASK")).thenReturn(enabled);

        listener.onMessage(properties.getSyncTopic(), "remote-node-a|SYNC_TASK");
        verify(taskScheduler, times(1)).schedule(any(Runnable.class), any(CronTrigger.class));

        TimedTask disabled = TimedTask.builder()
                .id("SYNC_TASK")
                .taskName("同步任务")
                .cron("0 0/10 * * * ?")
                .status(false)
                .build();
        when(timedTaskService.getById("SYNC_TASK")).thenReturn(disabled);

        listener.onMessage(properties.getSyncTopic(), "remote-node-a|SYNC_TASK");
        verify(firstFuture).cancel(false);

        dynamicTaskManager.destroy();
        verify(syncTopic).removeListener(1001);
    }

    /**
     * 验证 lili.timetask.enabled=false（纯 Web 节点）不注册本地调度，但仍可更新配置并广播给 Worker 节点。
     */
    @Test
    void testWebOnlyNodeSkipsLocalSchedulingButBroadcastsUpdates() {
        properties.setEnabled(false);
        dynamicTaskManager.init();
        verify(timedTaskService, never()).list();
        verify(syncTopic, never()).addListener(eq(String.class), any());

        TimedTask task = TimedTask.builder()
                .id("WEB_UPDATED_TASK")
                .taskName("管理端更新任务")
                .cron("0 0/5 * * * ?")
                .status(true)
                .build();
        when(timedTaskService.getById("WEB_UPDATED_TASK")).thenReturn(task);

        TimedTaskUpdateDTO dto = new TimedTaskUpdateDTO();
        dto.setId("WEB_UPDATED_TASK");
        dto.setCron("0 0 3 * * ?");
        dto.setStatus(true);
        dynamicTaskManager.updateTask(dto);

        verify(timedTaskService).updateById(task);
        verify(taskScheduler, never()).schedule(any(Runnable.class), any(CronTrigger.class));
        verify(syncTopic).publish(argThat((String msg) -> msg.endsWith("|WEB_UPDATED_TASK")));
    }
}
