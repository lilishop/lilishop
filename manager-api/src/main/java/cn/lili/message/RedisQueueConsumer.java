package cn.lili.message;

import cn.hutool.core.thread.ThreadFactoryBuilder;
import cn.lili.common.properties.MessageTopicProperties;
import com.alibaba.fastjson2.JSON;
import jakarta.annotation.PreDestroy;
import lombok.extern.slf4j.Slf4j;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.context.event.ApplicationReadyEvent;
import org.springframework.context.event.EventListener;
import org.springframework.data.domain.Range;
import org.springframework.data.redis.connection.RedisStreamCommands;
import org.springframework.data.redis.connection.stream.ByteRecord;
import org.springframework.data.redis.connection.stream.Consumer;
import org.springframework.data.redis.connection.stream.MapRecord;
import org.springframework.data.redis.connection.stream.PendingMessage;
import org.springframework.data.redis.connection.stream.PendingMessages;
import org.springframework.data.redis.connection.stream.ReadOffset;
import org.springframework.data.redis.connection.stream.RecordId;
import org.springframework.data.redis.connection.stream.StreamOffset;
import org.springframework.data.redis.connection.stream.StreamReadOptions;
import org.springframework.data.redis.core.RedisCallback;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.stereotype.Component;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * 后台 Redis Stream 队列消费者
 * 采用消费者组（XREADGROUP + XACK）保障崩溃不丢消息：
 * 1、多 Stream 轮转 XREADGROUP 一次阻塞监听全部业务队列，避免空等与队头饥饿；
 * 2、仅在业务处理成功或安全转入重试/死信队列后才执行 XACK；
 * 3、后台定时通过 XPENDING + XCLAIM（兼容 Redis 5.0+）认领超时未确认消息，实现崩溃自动恢复；
 * 4、使用 Redis Lua 脚本原子将到期延时消息从 ZSet 搬运至对应 Stream。
 */
@Slf4j
@Component
@ConditionalOnProperty(name = "lili.message.consumer.enabled", havingValue = "true")
public class RedisQueueConsumer {

    /** 默认消费者组名 */
    public static final String CONSUMER_GROUP = "lili_consumer_group";
    /** 死信队列 Key */
    public static final String FAILED_KEY = LiliMessageTemplate.FAILED_KEY;
    /** 死信队列最大保留条数 */
    public static final long MAX_FAILED_QUEUE_SIZE = 10_000L;

    private static final int MAX_RETRY_COUNT = 3;
    private static final int READ_BATCH_SIZE = 10;
    private static final Duration READ_BLOCK_TIMEOUT = Duration.ofSeconds(1);
    private static final int DELAYED_BATCH_SIZE = 50;
    private static final Duration PENDING_IDLE_TIMEOUT = Duration.ofSeconds(60);
    private static final long PENDING_SCAN_INTERVAL_MS = 30_000L;
    private static final long PENDING_BATCH_SIZE = 20L;
    private static final long MAX_PENDING_DELIVERIES = 5L;
    private static final int MAX_ERROR_SUMMARY_LENGTH = 500;

    /**
     * 原子搬运到期延时消息的 Lua 脚本：一次完成 ZRANGEBYSCORE + ZREM + XADD（带近似 MAXLEN），避免搬运中途宕机丢消息。
     */
    static final DefaultRedisScript<Long> PROMOTE_DELAYED_SCRIPT = new DefaultRedisScript<>(
            "local msgs = redis.call('ZRANGEBYSCORE', KEYS[1], 0, ARGV[1], 'LIMIT', 0, tonumber(ARGV[2]))\n"
                    + "local moved = 0\n"
                    + "for _, msg in ipairs(msgs) do\n"
                    + "  if redis.call('ZREM', KEYS[1], msg) == 1 then\n"
                    + "    local ok, obj = pcall(cjson.decode, msg)\n"
                    + "    if ok and obj and obj.topic then\n"
                    + "      redis.call('XADD', ARGV[3] .. obj.topic, 'MAXLEN', '~', tonumber(ARGV[4]), '*', ARGV[5], msg)\n"
                    + "      moved = moved + 1\n"
                    + "    end\n"
                    + "  end\n"
                    + "end\n"
                    + "return moved",
            Long.class
    );

    /** Redis 字符串操作模板 */
    private final StringRedisTemplate stringRedisTemplate;
    /** 消息主题配置 */
    private final MessageTopicProperties properties;
    /** 消息分发器 */
    private final MessageDispatcher messageDispatcher;
    /** 当前实例唯一消费者名称，支持多实例同组水平扩展 */
    private final String consumerName = "consumer-" + UUID.randomUUID().toString().substring(0, 8);
    /**
     * 专用消息消费线程池：固定 3 个守护线程（分别负责 Stream 消费、延时消息搬运、Pending 崩溃认领）
     */
    private final ExecutorService executor = new ThreadPoolExecutor(
            3,
            3,
            0L,
            TimeUnit.MILLISECONDS,
            new LinkedBlockingQueue<>(10),
            ThreadFactoryBuilder.create()
                    .setNamePrefix("lili-redis-consumer-")
                    .setDaemon(true)
                    .setUncaughtExceptionHandler((t, e) -> log.error("Redis 消费线程 [{}] 发生未捕获异常", t.getName(), e))
                    .build(),
            new ThreadPoolExecutor.AbortPolicy()
    );
    private final AtomicBoolean running = new AtomicBoolean(false);

    public RedisQueueConsumer(StringRedisTemplate stringRedisTemplate,
                              MessageTopicProperties properties,
                              MessageDispatcher messageDispatcher) {
        this.stringRedisTemplate = stringRedisTemplate;
        this.properties = properties;
        this.messageDispatcher = messageDispatcher;
    }

    @EventListener(ApplicationReadyEvent.class)
    public void start() {
        if (!running.compareAndSet(false, true)) {
            return;
        }
        List<String> streamKeys = buildStreamKeys();
        ensureConsumerGroups(streamKeys);
        log.info("Redis stream consumer started, group={}, consumer={}, streams={}",
                CONSUMER_GROUP, consumerName, streamKeys);
        executor.submit(() -> consumeLoop(streamKeys));
        executor.submit(this::processDelayedMessages);
        executor.submit(() -> reclaimPendingLoop(streamKeys));
    }

    @PreDestroy
    public void stop() {
        running.set(false);
        executor.shutdown();
        try {
            if (!executor.awaitTermination(5, TimeUnit.SECONDS)) {
                executor.shutdownNow();
            }
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            executor.shutdownNow();
        }
    }

    /**
     * 汇总所有已配置的业务消息 Stream Key。
     *
     * @return Redis Stream Key 列表
     */
    List<String> buildStreamKeys() {
        List<String> keys = new ArrayList<>();
        addStreamKey(keys, properties.getGoodsTopic());
        addStreamKey(keys, properties.getOrderTopic());
        addStreamKey(keys, properties.getMemberTopic());
        addStreamKey(keys, properties.getStoreTopic());
        addStreamKey(keys, properties.getAfterSaleTopic());
        addStreamKey(keys, properties.getNoticeTopic());
        addStreamKey(keys, properties.getPromotionTopic());
        addStreamKey(keys, properties.getStockFlowTopic());
        return keys;
    }

    private void addStreamKey(List<String> keys, String topic) {
        if (topic != null && !topic.isBlank()) {
            keys.add(LiliMessageTemplate.STREAM_PREFIX + topic);
        }
    }

    /**
     * 为所有业务 Stream 初始化消费者组（不存在时自动 MKSTREAM 创建，已存在时忽略 BUSYGROUP）。
     *
     * @param streamKeys 业务 Stream Key 列表
     */
    void ensureConsumerGroups(List<String> streamKeys) {
        for (String streamKey : streamKeys) {
            try {
                byte[] keyBytes = streamKey.getBytes(StandardCharsets.UTF_8);
                stringRedisTemplate.execute((RedisCallback<String>) connection ->
                        connection.streamCommands().xGroupCreate(keyBytes, CONSUMER_GROUP, ReadOffset.from("0-0"), true));
            } catch (Exception e) {
                if (isBusyGroupError(e)) {
                    log.debug("Redis stream group already exists: stream={}, group={}", streamKey, CONSUMER_GROUP);
                } else {
                    log.warn("Ensure Redis stream group failed: stream={}, group={}", streamKey, CONSUMER_GROUP, e);
                }
            }
        }
    }

    private boolean isBusyGroupError(Throwable throwable) {
        Throwable cursor = throwable;
        while (cursor != null) {
            String msg = cursor.getMessage();
            if (msg != null && msg.contains("BUSYGROUP")) {
                return true;
            }
            cursor = cursor.getCause();
        }
        return false;
    }

    private boolean isNoGroupError(Throwable throwable) {
        Throwable cursor = throwable;
        while (cursor != null) {
            String msg = cursor.getMessage();
            if (msg != null && msg.contains("NOGROUP")) {
                return true;
            }
            cursor = cursor.getCause();
        }
        return false;
    }

    private void consumeLoop(List<String> streamKeys) {
        if (streamKeys.isEmpty()) {
            log.warn("Redis stream consumer found no configured topics, consume loop exited");
            return;
        }
        int cursor = 0;
        while (running.get()) {
            try {
                StreamOffset<String>[] offsets = buildRotatedOffsets(streamKeys, cursor);
                cursor = (cursor + 1) % streamKeys.size();
                List<MapRecord<String, Object, Object>> records = stringRedisTemplate.opsForStream().read(
                        Consumer.from(CONSUMER_GROUP, consumerName),
                        StreamReadOptions.empty().count(READ_BATCH_SIZE).block(READ_BLOCK_TIMEOUT),
                        offsets
                );
                if (records != null) {
                    for (MapRecord<String, Object, Object> record : records) {
                        Object rawPayload = record.getValue().get(LiliMessageTemplate.PAYLOAD_FIELD);
                        String json = rawPayload == null ? null : String.valueOf(rawPayload);
                        processRecord(record.getStream(), record.getId(), json);
                    }
                }
            } catch (Exception e) {
                if (!running.get()) {
                    break;
                }
                if (isNoGroupError(e)) {
                    log.warn("Detected NOGROUP on Redis stream, recreating consumer groups");
                    ensureConsumerGroups(streamKeys);
                    continue;
                }
                log.error("redis stream consume error", e);
                sleepQuietly(1000);
            }
        }
    }

    /**
     * 按起始游标轮转构造 StreamOffset 数组，保证高流量下各业务队列公平消费、不发生饥饿。
     *
     * @param streamKeys Stream Key 列表
     * @param startIdx   本轮起始索引
     * @return 轮转后的 StreamOffset 数组
     */
    @SuppressWarnings("unchecked")
    StreamOffset<String>[] buildRotatedOffsets(List<String> streamKeys, int startIdx) {
        int size = streamKeys.size();
        StreamOffset<String>[] offsets = new StreamOffset[size];
        for (int i = 0; i < size; i++) {
            String key = streamKeys.get((startIdx + i) % size);
            offsets[i] = StreamOffset.create(key, ReadOffset.lastConsumed());
        }
        return offsets;
    }

    /**
     * 处理单条 Stream 记录：业务执行成功或失败转储成功后再执行 XACK；
     * 若异常转储阶段本身失败（如 Redis 断连），不执行 XACK，保留在 Pending 中等待恢复认领。
     *
     * @param streamKey Stream Key
     * @param recordId  Stream 记录 ID
     * @param json      消息 JSON
     */
    void processRecord(String streamKey, RecordId recordId, String json) {
        if (json == null || json.isBlank()) {
            acknowledge(streamKey, recordId);
            return;
        }
        QueueMessage message = null;
        try {
            message = JSON.parseObject(json, QueueMessage.class);
            messageDispatcher.dispatch(message);
            acknowledge(streamKey, recordId);
        } catch (Exception e) {
            log.error("dispatch stream message failed, stream={}, id={}, json={}", streamKey, recordId, json, e);
            if (handleFailure(json, message, e)) {
                acknowledge(streamKey, recordId);
            }
        }
    }

    private void acknowledge(String streamKey, RecordId recordId) {
        try {
            stringRedisTemplate.opsForStream().acknowledge(streamKey, CONSUMER_GROUP, recordId);
        } catch (Exception e) {
            log.error("acknowledge redis stream record failed, stream={}, id={}", streamKey, recordId, e);
        }
    }

    private void processDelayedMessages() {
        while (running.get()) {
            try {
                long moved = promoteDueDelayedMessages(Instant.now().getEpochSecond());
                if (moved < DELAYED_BATCH_SIZE) {
                    Thread.sleep(500);
                }
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                break;
            } catch (Exception e) {
                log.error("redis delayed queue error", e);
                sleepQuietly(1000);
            }
        }
    }

    /**
     * 通过 Lua 脚本原子搬运已到期的延时消息至对应业务 Stream。
     *
     * @param nowEpochSeconds 当前 Unix 秒时间戳
     * @return 本次成功搬运的消息数量
     */
    long promoteDueDelayedMessages(long nowEpochSeconds) {
        Long moved = stringRedisTemplate.execute(
                PROMOTE_DELAYED_SCRIPT,
                Collections.singletonList(LiliMessageTemplate.DELAY_KEY),
                String.valueOf(nowEpochSeconds),
                String.valueOf(DELAYED_BATCH_SIZE),
                LiliMessageTemplate.STREAM_PREFIX,
                String.valueOf(LiliMessageTemplate.MAX_STREAM_LENGTH),
                LiliMessageTemplate.PAYLOAD_FIELD
        );
        return moved == null ? 0L : moved;
    }

    private void reclaimPendingLoop(List<String> streamKeys) {
        while (running.get()) {
            try {
                Thread.sleep(PENDING_SCAN_INTERVAL_MS);
                for (String streamKey : streamKeys) {
                    if (!running.get()) {
                        break;
                    }
                    reclaimPendingForStream(streamKey);
                }
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                break;
            } catch (Exception e) {
                log.error("redis stream pending reclaim error", e);
                sleepQuietly(2000);
            }
        }
    }

    /**
     * 扫描并认领指定 Stream 中空闲超时的未确认消息（兼容 Redis 5.0+ 的 XPENDING + XCLAIM）。
     * 对连续崩溃投递超过上限的毒丸消息直接转入死信队列并 XACK，防止无限触发崩溃循环。
     *
     * @param streamKey Stream Key
     */
    void reclaimPendingForStream(String streamKey) {
        PendingMessages pendingMessages = stringRedisTemplate.opsForStream().pending(
                streamKey, CONSUMER_GROUP, Range.unbounded(), PENDING_BATCH_SIZE);
        if (pendingMessages == null || pendingMessages.isEmpty()) {
            return;
        }
        byte[] keyBytes = streamKey.getBytes(StandardCharsets.UTF_8);
        for (PendingMessage pending : pendingMessages) {
            if (pending.getElapsedTimeSinceLastDelivery().compareTo(PENDING_IDLE_TIMEOUT) < 0) {
                continue;
            }
            RecordId recordId = pending.getId();
            List<ByteRecord> claimed = stringRedisTemplate.execute((RedisCallback<List<ByteRecord>>) connection ->
                    connection.streamCommands().xClaim(
                            keyBytes,
                            CONSUMER_GROUP,
                            consumerName,
                            RedisStreamCommands.XClaimOptions.minIdle(PENDING_IDLE_TIMEOUT).ids(recordId)
                    ));
            if (claimed == null || claimed.isEmpty()) {
                continue;
            }
            for (ByteRecord record : claimed) {
                String json = extractPayload(record);
                if (pending.getTotalDeliveryCount() >= MAX_PENDING_DELIVERIES) {
                    log.error("stream pending record exceeded max deliveries ({}), moving to dead letter queue: stream={}, id={}",
                            MAX_PENDING_DELIVERIES, streamKey, record.getId());
                    if (json == null || pushToFailedQueue(enrichPoisonPayload(json))) {
                        acknowledge(streamKey, record.getId());
                    }
                } else {
                    log.warn("reclaimed idle pending stream record: stream={}, id={}, deliveries={}",
                            streamKey, record.getId(), pending.getTotalDeliveryCount());
                    processRecord(streamKey, record.getId(), json);
                }
            }
        }
    }

    private String extractPayload(ByteRecord record) {
        if (record == null || record.getValue() == null) {
            return null;
        }
        for (Map.Entry<byte[], byte[]> entry : record.getValue().entrySet()) {
            if (entry.getKey() != null
                    && LiliMessageTemplate.PAYLOAD_FIELD.equals(new String(entry.getKey(), StandardCharsets.UTF_8))) {
                return entry.getValue() == null ? null : new String(entry.getValue(), StandardCharsets.UTF_8);
            }
        }
        return null;
    }

    /**
     * 处理消费异常：未达最大重试次数则回写延时队列（附带最近异常摘要）；达到上限则补充失败时间与异常摘要后转入死信队列。
     *
     * @param json    原始消息 JSON
     * @param message 反序列化后的消息对象，可能为空
     * @param e       消费过程抛出的异常
     * @return 是否已安全持久化（返回 {@code true} 后才可对原 Stream 记录执行 XACK）
     */
    private boolean handleFailure(String json, QueueMessage message, Exception e) {
        String errorSummary = formatErrorSummary(e);
        try {
            if (message == null || message.getTopic() == null) {
                return pushToFailedQueue(json);
            }
            message.setLastError(errorSummary);
            int retryCount = message.getRetryCount() == null ? 0 : message.getRetryCount();
            if (retryCount < MAX_RETRY_COUNT) {
                message.setRetryCount(retryCount + 1);
                String retryJson = JSON.toJSONString(message);
                long delaySeconds = getRetryDelaySeconds(retryCount + 1);
                double score = Instant.now().getEpochSecond() + delaySeconds;
                stringRedisTemplate.opsForZSet().add(LiliMessageTemplate.DELAY_KEY, retryJson, score);
                log.warn("message dispatch failed, scheduled retry: messageId={}, topic={}, tag={}, retryCount={}, delaySeconds={}",
                        message.getMessageId(), message.getTopic(), message.getTag(), message.getRetryCount(), delaySeconds);
                return true;
            }
            message.setFailedAt(System.currentTimeMillis());
            String failedJson = JSON.toJSONString(message);
            boolean pushed = pushToFailedQueue(failedJson);
            log.error("message exceeded max retry limit ({}), moved to dead letter queue: messageId={}, topic={}, tag={}, error={}",
                    MAX_RETRY_COUNT, message.getMessageId(), message.getTopic(), message.getTag(), errorSummary);
            return pushed;
        } catch (Exception ex) {
            log.error("handleFailure execute error, fallback pushing to failed queue", ex);
            return pushToFailedQueue(json);
        }
    }

    /**
     * 为因反复崩溃投递超限被认领的毒丸消息补充失败时间与异常说明，便于死信界面排查。
     *
     * @param json 原始消息 JSON
     * @return 补充元数据后的 JSON（若原文非合法 JSON 则原样返回）
     */
    private String enrichPoisonPayload(String json) {
        try {
            QueueMessage parsed = JSON.parseObject(json, QueueMessage.class);
            if (parsed == null) {
                return json;
            }
            parsed.setFailedAt(System.currentTimeMillis());
            parsed.setLastError("超过最大崩溃投递次数(" + MAX_PENDING_DELIVERIES + ")，疑似毒丸消息");
            return JSON.toJSONString(parsed);
        } catch (Exception ignore) {
            return json;
        }
    }

    /**
     * 格式化消费异常摘要并截断长度，避免超长堆栈文本占用 Redis 内存。
     *
     * @param throwable 原始异常
     * @return 最多 500 字符的异常摘要
     */
    private String formatErrorSummary(Throwable throwable) {
        if (throwable == null) {
            return "Unknown error";
        }
        Throwable root = throwable;
        while (root.getCause() != null && (root.getMessage() == null || root.getMessage().isBlank())) {
            root = root.getCause();
        }
        String className = root.getClass().getSimpleName();
        String msg = root.getMessage();
        String summary = (msg == null || msg.isBlank()) ? className : className + ": " + msg.trim();
        if (summary.length() > MAX_ERROR_SUMMARY_LENGTH) {
            return summary.substring(0, MAX_ERROR_SUMMARY_LENGTH) + "...";
        }
        return summary;
    }

    /**
     * 写入死信队列并裁剪保留上限，防止异常消息无限堆积耗尽 Redis 内存。
     *
     * @param payload 待写入的死信 JSON
     * @return 是否成功写入死信队列
     */
    private boolean pushToFailedQueue(String payload) {
        try {
            stringRedisTemplate.opsForList().leftPush(FAILED_KEY, payload);
            stringRedisTemplate.opsForList().trim(FAILED_KEY, 0, MAX_FAILED_QUEUE_SIZE - 1);
            return true;
        } catch (Exception e) {
            log.error("pushToFailedQueue failed, payload will remain pending for recovery", e);
            return false;
        }
    }

    private long getRetryDelaySeconds(int retryCount) {
        return switch (retryCount) {
            case 1 -> 5L;
            case 2 -> 30L;
            default -> 120L;
        };
    }

    private void sleepQuietly(long millis) {
        try {
            Thread.sleep(millis);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
        }
    }
}
