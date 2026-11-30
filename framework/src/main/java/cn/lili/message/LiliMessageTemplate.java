package cn.lili.message;

import com.alibaba.fastjson2.JSON;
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
import java.util.concurrent.TimeUnit;

/**
 * 基于 Redis Stream / ZSet 的跨进程消息队列，替代 RocketMQ。
 * 即时消息通过 XADD 写入 Redis Stream（配合消费者组 XREADGROUP + XACK 防崩溃丢消息），
 * 延时消息通过 ZSet 按到期时间戳排序，由消费者原子搬运至对应 Stream。
 */
@Slf4j
@Component
public class LiliMessageTemplate {

    /** Stream Key 前缀（按业务 Topic 隔离） */
    public static final String STREAM_PREFIX = "lili:mq:stream:";

    /** 延时消息 ZSet Key */
    public static final String DELAY_KEY = "lili:mq:delayed";

    /** Stream 记录中承载消息 JSON 的字段名 */
    public static final String PAYLOAD_FIELD = "payload";

    /** 单条业务 Stream 近似最大保留长度，防止历史已确认记录无限增长 */
    public static final long MAX_STREAM_LENGTH = 100_000L;

    /**
     * 延时级别对应秒数（level 0 表示不延迟）。
     */
    private static final int[] DELAY_SECONDS = {
            0, 1, 5, 10, 30, 60, 120, 180, 240, 300, 360, 420, 480, 540, 600,
            1200, 1800, 3600, 7200
    };

    /** Redis 字符串操作模板 */
    private final StringRedisTemplate stringRedisTemplate;

    public LiliMessageTemplate(StringRedisTemplate stringRedisTemplate) {
        this.stringRedisTemplate = stringRedisTemplate;
    }

    public void asyncSend(String destination, Object payload, MessageSendCallback sendCallback) {
        asyncSend(destination, payload, sendCallback, 3000);
    }

    public void asyncSend(String destination, Object payload, MessageSendCallback sendCallback, long timeout) {
        try {
            publish(destination, payload, null);
            if (sendCallback != null) {
                sendCallback.onSuccess(successResult());
            }
        } catch (Exception e) {
            log.error("async send failed, destination={}", destination, e);
            if (sendCallback != null) {
                sendCallback.onException(e);
            }
        }
    }

    public void asyncSend(String destination, Message<?> message, MessageSendCallback sendCallback) {
        asyncSend(destination, (Object) message, sendCallback);
    }

    public void asyncSend(String destination, Message<?> message, MessageSendCallback sendCallback, long timeout) {
        asyncSend(destination, (Object) message, sendCallback, timeout);
    }

    public SendResult syncSend(String destination, Object payload) {
        publish(destination, payload, null);
        return successResult();
    }

    public SendResult syncSend(String destination, Message<?> message) {
        publish(destination, message, null);
        return successResult();
    }

    public SendResult syncSend(String destination, Object payload, long timeout, int delayLevel) {
        publish(destination, payload, delayLevelToSeconds(delayLevel));
        return successResult();
    }

    public void sendOneWay(String destination, Object payload) {
        publish(destination, payload, null);
    }

    public void sendOneWay(String destination, Message<?> message) {
        publish(destination, message, null);
    }

    private void publish(String destination, Object payload, Long delaySeconds) {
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
            return;
        }
        doPublish(destination, payload, delaySeconds);
    }

    private void doPublish(String destination, Object payload, Long delaySeconds) {
        try {
            Destination parsed = Destination.parse(destination);
            QueueMessage queueMessage = new QueueMessage(
                    parsed.topic(),
                    parsed.tag(),
                    toBody(payload)
            );
            String json = JSON.toJSONString(queueMessage);
            if (delaySeconds != null && delaySeconds > 0) {
                double score = Instant.now().getEpochSecond() + delaySeconds;
                stringRedisTemplate.opsForZSet().add(DELAY_KEY, json, score);
                log.debug("queued delayed message messageId={}, topic={}, tag={}, delaySeconds={}",
                        queueMessage.getMessageId(), parsed.topic(), parsed.tag(), delaySeconds);
                return;
            }
            addToStream(STREAM_PREFIX + parsed.topic(), json);
            log.debug("queued stream message messageId={}, topic={}, tag={}",
                    queueMessage.getMessageId(), parsed.topic(), parsed.tag());
        } catch (Exception e) {
            log.error("doPublish message to redis failed, destination={}", destination, e);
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

    private SendResult successResult() {
        SendResult sendResult = new SendResult();
        sendResult.setSendStatus(SendStatus.SEND_OK);
        return sendResult;
    }

    private long delayLevelToSeconds(int delayLevel) {
        if (delayLevel <= 0) {
            return 0;
        }
        if (delayLevel < DELAY_SECONDS.length) {
            return DELAY_SECONDS[delayLevel];
        }
        return DELAY_SECONDS[DELAY_SECONDS.length - 1];
    }

    private record Destination(String topic, String tag) {
        private static Destination parse(String destination) {
            String[] parts = destination == null ? new String[]{""} : destination.split(":", 2);
            return new Destination(parts[0], parts.length > 1 ? parts[1] : null);
        }
    }
}
