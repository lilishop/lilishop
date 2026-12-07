package cn.lili.message;

import com.alibaba.fastjson2.JSON;
import jakarta.annotation.PreDestroy;
import lombok.extern.slf4j.Slf4j;
import org.springframework.data.redis.connection.RedisStreamCommands;
import org.springframework.data.redis.connection.stream.RecordId;
import org.springframework.data.redis.connection.stream.StreamRecords;
import org.springframework.data.redis.core.RedisCallback;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.messaging.Message;
import org.springframework.stereotype.Component;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;

import java.nio.charset.StandardCharsets;
import java.time.Instant;
import java.util.Collections;
import java.util.Deque;
import java.util.concurrent.ConcurrentLinkedDeque;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

/**
 * 基于 Redis Stream / ZSet 的跨进程消息队列，替代 RocketMQ。
 * <p>关键可靠性与重试边界：
 * <ul>
 *     <li>即时消息通过 {@code XADD} 写入 Redis Stream（配合消费者组 {@code XREADGROUP + XACK} 防崩溃丢消息），
 *     延时消息通过 ZSet 按到期时间戳排序，由消费者原子搬运至对应 Stream；</li>
 *     <li>处于 Spring 事务中时通过 {@code afterCommit} 延后发送，避免事务回滚产生脏消息；</li>
 *     <li>写入 Redis 遇到瞬时抖动时执行最多 3 次短指数退避重试（50ms → 200ms），仍失败则转入有界本地内存补偿队列
 *     （容量上限 2,000 条防 OOM），由守护线程每 5 秒自动补发，避免单机短时闪断静默丢消息。</li>
 * </ul>
 */
@Slf4j
@Component
public class LiliMessageTemplate {

    /** Stream Key 前缀（按业务 Topic 隔离） */
    public static final String STREAM_PREFIX = "lili:mq:stream:";

    /** 延时消息 ZSet Key */
    public static final String DELAY_KEY = "lili:mq:delayed";

    /** 死信消息 List Key（消费超限或毒丸消息落库位置） */
    public static final String FAILED_KEY = "lili:mq:failed";

    /** Stream 记录中承载消息 JSON 的字段名 */
    public static final String PAYLOAD_FIELD = "payload";

    /** 单条业务 Stream 近似最大保留长度，防止历史已确认记录无限增长 */
    public static final long MAX_STREAM_LENGTH = 100_000L;

    /** 单次发送瞬时退避间隔（毫秒），共尝试 1 + 2 = 3 次，总阻塞上限约 250ms */
    private static final long[] DEFAULT_RETRY_DELAYS_MS = {50L, 200L};

    /** 本地待补偿队列最大容量，防止 Redis 长时间宕机导致 JVM 内存溢出 */
    private static final int DEFAULT_MAX_COMPENSATION_SIZE = 2_000;

    /** 后台补偿补发间隔（秒） */
    private static final long COMPENSATION_FLUSH_INTERVAL_SECONDS = 5L;

    /**
     * 延时级别对应秒数（level 0 表示不延迟）。
     */
    private static final int[] DELAY_SECONDS = {
            0, 1, 5, 10, 30, 60, 120, 180, 240, 300, 360, 420, 480, 540, 600,
            1200, 1800, 3600, 7200
    };

    /** Redis 字符串操作模板 */
    private final StringRedisTemplate stringRedisTemplate;

    /** 发送失败短退避间隔数组（毫秒） */
    private final long[] retryDelaysMs;

    /** 本地待补偿队列最大容量 */
    private final int maxCompensationSize;

    /** 发送失败后的有界本地待补偿队列 */
    private final Deque<PendingPublish> compensationQueue = new ConcurrentLinkedDeque<>();

    /** 当前待补偿队列实时条数（配合 ConcurrentLinkedDeque 实现 O(1) 容量控制） */
    private final AtomicInteger pendingCompensationCount = new AtomicInteger(0);

    /** 因本地补偿队列满而丢弃的累计条数（用于监控告警） */
    private final AtomicLong droppedCompensationCount = new AtomicLong(0);

    /** 后台定时补偿补发调度器（测试模式下可不启动） */
    private final ScheduledExecutorService compensationScheduler;

    /**
     * 生产环境主构造器（单构造器无 {@code @Autowired}，自动启动后台 5 秒周期补偿线程）。
     *
     * @param stringRedisTemplate Redis 字符串操作模板
     */
    public LiliMessageTemplate(StringRedisTemplate stringRedisTemplate) {
        this(stringRedisTemplate, DEFAULT_RETRY_DELAYS_MS, DEFAULT_MAX_COMPENSATION_SIZE, true);
    }

    /**
     * 内部全参构造器，供生产主构造器与单元测试工厂复用。
     *
     * @param stringRedisTemplate Redis 字符串操作模板
     * @param retryDelaysMs       重试等待间隔数组（毫秒），长度决定重试次数
     * @param maxCompensationSize 本地补偿队列最大容量
     * @param autoScheduleFlush   是否启动后台定时补发线程
     */
    private LiliMessageTemplate(StringRedisTemplate stringRedisTemplate,
                                long[] retryDelaysMs,
                                int maxCompensationSize,
                                boolean autoScheduleFlush) {
        this.stringRedisTemplate = stringRedisTemplate;
        this.retryDelaysMs = retryDelaysMs == null ? new long[0] : retryDelaysMs.clone();
        this.maxCompensationSize = Math.max(1, maxCompensationSize);
        if (autoScheduleFlush) {
            this.compensationScheduler = Executors.newSingleThreadScheduledExecutor(r -> {
                Thread thread = new Thread(r, "lili-mq-publish-compensator");
                thread.setDaemon(true);
                return thread;
            });
            this.compensationScheduler.scheduleWithFixedDelay(
                    this::flushCompensationQueueSafely,
                    COMPENSATION_FLUSH_INTERVAL_SECONDS,
                    COMPENSATION_FLUSH_INTERVAL_SECONDS,
                    TimeUnit.SECONDS
            );
        } else {
            this.compensationScheduler = null;
        }
    }

    /**
     * 供单元测试构造定制退避间隔、队列容量与调度开关的工厂方法。
     *
     * @param stringRedisTemplate Redis 字符串操作模板
     * @param retryDelaysMs       重试等待间隔数组（毫秒）
     * @param maxCompensationSize 本地补偿队列最大容量
     * @param autoScheduleFlush   是否启动后台定时补发线程
     * @return 测试用 {@link LiliMessageTemplate} 实例
     */
    static LiliMessageTemplate forTest(StringRedisTemplate stringRedisTemplate,
                                       long[] retryDelaysMs,
                                       int maxCompensationSize,
                                       boolean autoScheduleFlush) {
        return new LiliMessageTemplate(stringRedisTemplate, retryDelaysMs, maxCompensationSize, autoScheduleFlush);
    }

    /**
     * 异步语义发送消息（默认 3000ms 超时参数保留兼容）。
     *
     * @param destination  目标主题（支持 {@code topic:tag}）
     * @param payload      消息负载
     * @param sendCallback 发送结果回调，可为空
     */
    public void asyncSend(String destination, Object payload, MessageSendCallback sendCallback) {
        asyncSend(destination, payload, sendCallback, 3000);
    }

    /**
     * 异步语义发送消息；非事务场景下若所有重试均失败，仍会触发回调 {@link MessageSendCallback#onException(Throwable)} 并写入本地补偿队列。
     *
     * @param destination  目标主题（支持 {@code topic:tag}）
     * @param payload      消息负载
     * @param sendCallback 发送结果回调，可为空
     * @param timeout      兼容保留的超时参数（毫秒）
     */
    public void asyncSend(String destination, Object payload, MessageSendCallback sendCallback, long timeout) {
        try {
            Exception failure = publish(destination, payload, null);
            if (failure == null) {
                if (sendCallback != null) {
                    sendCallback.onSuccess(successResult());
                }
            } else if (sendCallback != null) {
                sendCallback.onException(failure);
            }
        } catch (Exception e) {
            log.error("async send failed, destination={}", destination, e);
            if (sendCallback != null) {
                sendCallback.onException(e);
            }
        }
    }

    /**
     * 发送 Spring {@link Message} 包装的消息。
     *
     * @param destination  目标主题
     * @param message      Spring 消息对象
     * @param sendCallback 发送回调
     */
    public void asyncSend(String destination, Message<?> message, MessageSendCallback sendCallback) {
        asyncSend(destination, (Object) message, sendCallback);
    }

    /**
     * 发送 Spring {@link Message} 包装的消息（带兼容超时参数）。
     *
     * @param destination  目标主题
     * @param message      Spring 消息对象
     * @param sendCallback 发送回调
     * @param timeout      兼容超时参数（毫秒）
     */
    public void asyncSend(String destination, Message<?> message, MessageSendCallback sendCallback, long timeout) {
        asyncSend(destination, (Object) message, sendCallback, timeout);
    }

    /**
     * 同步语义发送即时消息。
     *
     * @param destination 目标主题
     * @param payload     消息负载
     * @return 发送结果
     */
    public SendResult syncSend(String destination, Object payload) {
        publish(destination, payload, null);
        return successResult();
    }

    /**
     * 同步语义发送 Spring {@link Message} 即时消息。
     *
     * @param destination 目标主题
     * @param message     Spring 消息对象
     * @return 发送结果
     */
    public SendResult syncSend(String destination, Message<?> message) {
        publish(destination, message, null);
        return successResult();
    }

    /**
     * 同步语义发送按延时等级计算的延时消息。
     *
     * @param destination 目标主题
     * @param payload     消息负载
     * @param timeout     兼容超时参数（毫秒）
     * @param delayLevel  延时等级（0 表示不延迟）
     * @return 发送结果
     */
    public SendResult syncSend(String destination, Object payload, long timeout, int delayLevel) {
        publish(destination, payload, delayLevelToSeconds(delayLevel));
        return successResult();
    }

    /**
     * 单向发送消息。
     *
     * @param destination 目标主题
     * @param payload     消息负载
     */
    public void sendOneWay(String destination, Object payload) {
        publish(destination, payload, null);
    }

    /**
     * 单向发送 Spring {@link Message} 消息。
     *
     * @param destination 目标主题
     * @param message     Spring 消息对象
     */
    public void sendOneWay(String destination, Message<?> message) {
        publish(destination, message, null);
    }

    /**
     * 主动尝试将本地待补偿队列中的消息补发回 Redis；遇到首次失败即停止本轮并放回队头，等待下轮重试。
     *
     * @return 本轮成功补发回 Redis 的消息条数
     */
    public int flushCompensationQueue() {
        int batchLimit = pendingCompensationCount.get();
        if (batchLimit <= 0) {
            return 0;
        }
        int flushed = 0;
        for (int i = 0; i < batchLimit; i++) {
            PendingPublish item = compensationQueue.pollFirst();
            if (item == null) {
                break;
            }
            pendingCompensationCount.decrementAndGet();
            try {
                writeToRedis(item.topic(), item.json(), item.dueEpochSeconds());
                flushed++;
                log.info("本地补偿队列消息补发成功 messageId={}, topic={}, tag={}",
                        item.messageId(), item.topic(), item.tag());
            } catch (Exception e) {
                // Redis 仍未恢复：放回队头并终止本轮扫描，避免无意义空转
                compensationQueue.offerFirst(item);
                pendingCompensationCount.incrementAndGet();
                log.warn("本地补偿队列补发仍失败，等待下轮重试 messageId={}, topic={}, remaining={}",
                        item.messageId(), item.topic(), pendingCompensationCount.get(), e);
                break;
            }
        }
        return flushed;
    }

    /**
     * 获取当前实例发送端内存待补偿消息条数。
     *
     * @return 待补偿条数
     */
    public int getPendingCompensationCount() {
        return Math.max(0, pendingCompensationCount.get());
    }

    /**
     * 获取当前实例因本地补偿队列达到容量上限而被丢弃的累计消息条数。
     *
     * @return 累计丢弃条数
     */
    public long getDroppedCompensationCount() {
        return droppedCompensationCount.get();
    }

    /**
     * 应用优雅停机时做最后一次尽力补发并关闭补偿调度器；若仍有未发出消息则输出 ERROR 日志留痕。
     */
    @PreDestroy
    public void shutdown() {
        if (compensationScheduler != null) {
            compensationScheduler.shutdown();
            try {
                if (!compensationScheduler.awaitTermination(2, TimeUnit.SECONDS)) {
                    compensationScheduler.shutdownNow();
                }
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                compensationScheduler.shutdownNow();
            }
        }
        if (getPendingCompensationCount() > 0) {
            flushCompensationQueueSafely();
            int remaining = getPendingCompensationCount();
            if (remaining > 0) {
                PendingPublish sample = compensationQueue.peekFirst();
                log.error("应用停机时本地消息补偿队列仍有 {} 条未发出消息（样本 messageId={}，topic={}）",
                        remaining,
                        sample != null ? sample.messageId() : "",
                        sample != null ? sample.topic() : "");
            }
        }
    }

    /**
     * 根据事务上下文决定立即发送或注册 {@code afterCommit} 事务提交后发送。
     *
     * @param destination  目标主题
     * @param payload      消息负载
     * @param delaySeconds 延时秒数，为空或小于等于 0 表示即时消息
     * @return 同步立即发送时的最终异常（成功或延后提交时返回 {@code null}）
     */
    private Exception publish(String destination, Object payload, Long delaySeconds) {
        // 若当前处于 Spring 本地事务中，注册事务同步器，确保事务提交后再发送到 Redis，防止时序竞态或回滚导致脏消息
        if (TransactionSynchronizationManager.isActualTransactionActive()
                && TransactionSynchronizationManager.isSynchronizationActive()) {
            TransactionSynchronizationManager.registerSynchronization(new TransactionSynchronization() {
                @Override
                public void afterCommit() {
                    doPublish(destination, payload, delaySeconds);
                }
            });
            log.debug("transaction active, registered message to publish after commit: destination={}", destination);
            return null;
        }
        return doPublish(destination, payload, delaySeconds);
    }

    /**
     * 序列化消息并带短指数退避重试写入 Redis；重试全部失败时转入有界本地补偿队列。
     *
     * @param destination  目标主题
     * @param payload      消息负载
     * @param delaySeconds 延时秒数
     * @return 写入成功返回 {@code null}；全部重试失败返回最后一次异常
     */
    private Exception doPublish(String destination, Object payload, Long delaySeconds) {
        Destination parsed;
        QueueMessage queueMessage;
        String json;
        Long dueEpochSeconds;
        try {
            parsed = Destination.parse(destination);
            queueMessage = new QueueMessage(
                    parsed.topic(),
                    parsed.tag(),
                    toBody(payload)
            );
            json = JSON.toJSONString(queueMessage);
            dueEpochSeconds = (delaySeconds != null && delaySeconds > 0)
                    ? Instant.now().getEpochSecond() + delaySeconds
                    : null;
        } catch (Exception e) {
            log.error("serialize queue message failed, destination={}", destination, e);
            return e;
        }

        Exception lastException = null;
        int totalAttempts = 1 + retryDelaysMs.length;
        for (int attempt = 0; attempt < totalAttempts; attempt++) {
            try {
                writeToRedis(parsed.topic(), json, dueEpochSeconds);
                if (attempt > 0) {
                    log.info("消息经第 {} 次重试写入 Redis 成功 messageId={}, topic={}, tag={}",
                            attempt, queueMessage.getMessageId(), parsed.topic(), parsed.tag());
                } else {
                    log.debug("queued message messageId={}, topic={}, tag={}, delayed={}",
                            queueMessage.getMessageId(), parsed.topic(), parsed.tag(), dueEpochSeconds != null);
                }
                return null;
            } catch (Exception e) {
                lastException = e;
                if (attempt < retryDelaysMs.length) {
                    log.warn("写入 Redis 消息失败，准备第 {} 次重试 messageId={}, topic={}, delayMs={}",
                            attempt + 1, queueMessage.getMessageId(), parsed.topic(), retryDelaysMs[attempt]);
                    if (!sleepBeforeRetry(retryDelaysMs[attempt])) {
                        break;
                    }
                }
            }
        }

        enqueueCompensation(new PendingPublish(
                queueMessage.getMessageId(),
                parsed.topic(),
                parsed.tag(),
                json,
                dueEpochSeconds
        ), lastException);
        return lastException;
    }

    /**
     * 将单条消息写入 Redis Stream 或延时 ZSet。
     *
     * @param topic           业务主题名
     * @param json            序列化后的消息 JSON
     * @param dueEpochSeconds 延时消息到期时间戳（秒），为空表示写入即时 Stream
     */
    private void writeToRedis(String topic, String json, Long dueEpochSeconds) {
        if (dueEpochSeconds != null) {
            stringRedisTemplate.opsForZSet().add(DELAY_KEY, json, dueEpochSeconds);
            return;
        }
        addToStream(STREAM_PREFIX + topic, json);
    }

    /**
     * 将发送失败的消息写入有界本地内存补偿队列；若超过容量上限则丢弃并累加丢弃计数，防止 OOM。
     *
     * @param pending 待补偿消息条目
     * @param cause   最后一次失败异常
     */
    private void enqueueCompensation(PendingPublish pending, Exception cause) {
        int current = pendingCompensationCount.incrementAndGet();
        if (current > maxCompensationSize) {
            pendingCompensationCount.decrementAndGet();
            long dropped = droppedCompensationCount.incrementAndGet();
            log.error("发送消息到 Redis 失败且本地补偿队列已满（容量 {}），消息已丢弃 messageId={}, topic={}, tag={}, totalDropped={}",
                    maxCompensationSize, pending.messageId(), pending.topic(), pending.tag(), dropped, cause);
            return;
        }
        compensationQueue.offerLast(pending);
        log.error("发送消息到 Redis 重试后仍失败，已转入本地补偿队列等待自动补发 messageId={}, topic={}, tag={}, pendingCount={}",
                pending.messageId(), pending.topic(), pending.tag(), current, cause);
    }

    /**
     * 安全执行补偿队列补发，捕获未预期异常以免中断调度线程。
     */
    private void flushCompensationQueueSafely() {
        try {
            flushCompensationQueue();
        } catch (Exception e) {
            log.error("本地消息补偿定时任务执行异常", e);
        }
    }

    /**
     * 重试前短暂休眠；若线程被中断则恢复中断标记并返回 {@code false}。
     *
     * @param delayMs 休眠毫秒数
     * @return 是否正常完成等待
     */
    private boolean sleepBeforeRetry(long delayMs) {
        if (delayMs <= 0) {
            return true;
        }
        try {
            Thread.sleep(delayMs);
            return true;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return false;
        }
    }

    /**
     * 通过 XADD 写入 Redis Stream，并附带近似 MAXLEN 裁剪限制。
     *
     * @param streamKey Stream Key
     * @param json      序列化后的消息 JSON
     */
    private void addToStream(String streamKey, String json) {
        byte[] keyBytes = streamKey.getBytes(StandardCharsets.UTF_8);
        byte[] fieldBytes = PAYLOAD_FIELD.getBytes(StandardCharsets.UTF_8);
        byte[] valueBytes = json.getBytes(StandardCharsets.UTF_8);
        stringRedisTemplate.execute((RedisCallback<RecordId>) connection -> connection.streamCommands().xAdd(
                StreamRecords.rawBytes(Collections.singletonMap(fieldBytes, valueBytes)).withStreamKey(keyBytes),
                RedisStreamCommands.XAddOptions.maxlen(MAX_STREAM_LENGTH).approximateTrimming(true)
        ));
    }

    /**
     * 将业务负载统一转换为 UTF-8 字节数组。
     *
     * @param payload 原始负载或 Spring Message
     * @return UTF-8 字节数组
     */
    private byte[] toBody(Object payload) {
        Object realPayload = payload instanceof Message<?> message ? message.getPayload() : payload;
        if (realPayload == null) {
            return new byte[0];
        }
        if (realPayload instanceof byte[] bytes) {
            return bytes;
        }
        if (realPayload instanceof String text) {
            return text.getBytes(StandardCharsets.UTF_8);
        }
        return JSON.toJSONString(realPayload).getBytes(StandardCharsets.UTF_8);
    }

    /**
     * 构造成功发送结果对象。
     *
     * @return 状态为 {@link SendStatus#SEND_OK} 的结果
     */
    private SendResult successResult() {
        SendResult sendResult = new SendResult();
        sendResult.setSendStatus(SendStatus.SEND_OK);
        return sendResult;
    }

    /**
     * 将延时级别换算为延时秒数。
     *
     * @param delayLevel 延时级别
     * @return 延时秒数
     */
    private long delayLevelToSeconds(int delayLevel) {
        if (delayLevel <= 0) {
            return 0;
        }
        if (delayLevel < DELAY_SECONDS.length) {
            return DELAY_SECONDS[delayLevel];
        }
        return DELAY_SECONDS[DELAY_SECONDS.length - 1];
    }

    /**
     * 解析后的消息目标主题与标签记录。
     */
    private record Destination(String topic, String tag) {
        /**
         * 解析 {@code topic:tag} 格式的目标字符串。
         *
         * @param destination 原始目标串
         * @return 解析结果
         */
        private static Destination parse(String destination) {
            String[] parts = destination == null ? new String[]{""} : destination.split(":", 2);
            return new Destination(parts[0], parts.length > 1 ? parts[1] : null);
        }
    }

    /**
     * 本地待补偿发送条目。
     */
    private record PendingPublish(String messageId, String topic, String tag, String json, Long dueEpochSeconds) {
    }
}
