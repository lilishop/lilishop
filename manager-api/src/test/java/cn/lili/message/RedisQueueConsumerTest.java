package cn.lili.message;

import cn.lili.common.properties.MessageTopicProperties;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.data.redis.connection.stream.RecordId;
import org.springframework.data.redis.connection.stream.StreamOffset;
import org.springframework.data.redis.core.ListOperations;
import org.springframework.data.redis.core.StreamOperations;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ZSetOperations;

import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyDouble;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.*;

/**
 * Redis Stream 队列消费者单元测试
 * 验证多 Stream 轮转、延时消息唯一 ID 防覆盖、Lua 原子搬运、XACK 时机及失败重试/死信裁剪逻辑。
 *
 * @author Bulbasaur
 * @since 2026-12-01
 */
class RedisQueueConsumerTest {

    private StringRedisTemplate redisTemplate;
    private ListOperations<String, String> listOps;
    private ZSetOperations<String, String> zSetOps;
    private StreamOperations<String, Object, Object> streamOps;
    private MessageDispatcher dispatcher;
    private RedisQueueConsumer consumer;

    @BeforeEach
    @SuppressWarnings("unchecked")
    void setUp() {
        redisTemplate = mock(StringRedisTemplate.class);
        listOps = mock(ListOperations.class);
        zSetOps = mock(ZSetOperations.class);
        streamOps = mock(StreamOperations.class);
        when(redisTemplate.opsForList()).thenReturn(listOps);
        when(redisTemplate.opsForZSet()).thenReturn(zSetOps);
        when(redisTemplate.opsForStream()).thenReturn(streamOps);

        MessageTopicProperties properties = MessageTopicProperties.builder()
                .goodsTopic("lili_goods_topic")
                .orderTopic("lili_order_topic")
                .memberTopic("lili_member_topic")
                .storeTopic("lili_store_topic")
                .afterSaleTopic("lili_after_sale_topic")
                .noticeTopic("lili_notice_topic")
                .promotionTopic("lili_promotion_topic")
                .stockFlowTopic("lili_stock_flow_topic")
                .build();
        dispatcher = mock(MessageDispatcher.class);
        consumer = new RedisQueueConsumer(redisTemplate, properties, dispatcher);
    }

    /** 相同内容的延时消息必须携带不同的 messageId，避免在 Redis ZSet 中被去重覆盖。 */
    @Test
    void identicalPayloadsProduceDistinctMessageIds() {
        byte[] body = "{\"orderSn\":\"O1\"}".getBytes(StandardCharsets.UTF_8);
        QueueMessage first = new QueueMessage("lili_order_topic", "PAY", body);
        QueueMessage second = new QueueMessage("lili_order_topic", "PAY", body);

        assertThat(first.getMessageId()).isNotBlank();
        assertThat(second.getMessageId()).isNotBlank();
        assertThat(first.getMessageId()).isNotEqualTo(second.getMessageId());
        assertThat(JSON.toJSONString(first)).isNotEqualTo(JSON.toJSONString(second));
    }

    /** 多 Stream 轮转应按起始游标循环排列，保证高流量下各业务队列公平消费不饥饿。 */
    @Test
    void rotatesStreamOffsetsFairlyByCursor() {
        List<String> keys = List.of("s0", "s1", "s2");
        StreamOffset<String>[] rotated = consumer.buildRotatedOffsets(keys, 1);

        assertThat(rotated).hasSize(3);
        assertThat(rotated[0].getKey()).isEqualTo("s1");
        assertThat(rotated[1].getKey()).isEqualTo("s2");
        assertThat(rotated[2].getKey()).isEqualTo("s0");
    }

    /** 到期延时消息搬运应通过原子 Lua 脚本写入对应 Stream 并携带近似 MAXLEN 与 payload 字段。 */
    @Test
    void promotesDelayedMessagesUsingAtomicLuaScript() {
        when(redisTemplate.execute(
                eq(RedisQueueConsumer.PROMOTE_DELAYED_SCRIPT),
                eq(Collections.singletonList(LiliMessageTemplate.DELAY_KEY)),
                eq("1700000000"),
                eq("50"),
                eq(LiliMessageTemplate.STREAM_PREFIX),
                eq(String.valueOf(LiliMessageTemplate.MAX_STREAM_LENGTH)),
                eq(LiliMessageTemplate.PAYLOAD_FIELD)
        )).thenReturn(3L);

        long moved = consumer.promoteDueDelayedMessages(1700000000L);
        assertThat(moved).isEqualTo(3L);
    }

    /** 业务消费成功后必须对原 Stream 记录执行 XACK。 */
    @Test
    void acknowledgesStreamRecordAfterSuccessfulDispatch() {
        String streamKey = LiliMessageTemplate.STREAM_PREFIX + "lili_member_topic";
        RecordId recordId = RecordId.of("1700000000000-0");
        QueueMessage msg = new QueueMessage("lili_member_topic", "MEMBER_WITHDRAWAL", "{}".getBytes(StandardCharsets.UTF_8));

        consumer.processRecord(streamKey, recordId, JSON.toJSONString(msg));

        verify(dispatcher).dispatch(any(QueueMessage.class));
        verify(streamOps).acknowledge(streamKey, RedisQueueConsumer.CONSUMER_GROUP, recordId);
    }

    /** 消费失败未超限应递增 retryCount 进入延时重试并 XACK 原记录；达到上限后写入死信队列并裁剪上限后 XACK。 */
    @Test
    void retriesThenMovesToCappedDeadLetterQueueAndAcks() {
        doThrow(new RuntimeException("boom")).when(dispatcher).dispatch(any());
        String streamKey = LiliMessageTemplate.STREAM_PREFIX + "lili_member_topic";
        RecordId id1 = RecordId.of("1700000000001-0");
        RecordId id2 = RecordId.of("1700000000002-0");

        QueueMessage firstAttempt = new QueueMessage("lili_member_topic", "MEMBER_WITHDRAWAL", "{}".getBytes(StandardCharsets.UTF_8));
        consumer.processRecord(streamKey, id1, JSON.toJSONString(firstAttempt));

        ArgumentCaptor<String> retryCaptor = ArgumentCaptor.forClass(String.class);
        verify(zSetOps).add(eq(LiliMessageTemplate.DELAY_KEY), retryCaptor.capture(), anyDouble());
        verify(streamOps).acknowledge(streamKey, RedisQueueConsumer.CONSUMER_GROUP, id1);
        QueueMessage retried = JSON.parseObject(retryCaptor.getValue(), QueueMessage.class);
        assertThat(retried.getRetryCount()).isEqualTo(1);
        verify(listOps, never()).leftPush(eq(RedisQueueConsumer.FAILED_KEY), any());

        retried.setRetryCount(3);
        consumer.processRecord(streamKey, id2, JSON.toJSONString(retried));
        ArgumentCaptor<String> failedCaptor = ArgumentCaptor.forClass(String.class);
        verify(listOps).leftPush(eq(RedisQueueConsumer.FAILED_KEY), failedCaptor.capture());
        verify(listOps).trim(eq(RedisQueueConsumer.FAILED_KEY), eq(0L), eq(9999L));
        verify(streamOps).acknowledge(streamKey, RedisQueueConsumer.CONSUMER_GROUP, id2);
        QueueMessage deadLetter = JSON.parseObject(failedCaptor.getValue(), QueueMessage.class);
        assertThat(deadLetter.getLastError()).contains("RuntimeException: boom");
        assertThat(deadLetter.getFailedAt()).isNotNull();
    }

    /** 失败转储阶段 Redis 异常时不得执行 XACK，确保消息留在 Pending 列表等待崩溃认领。 */
    @Test
    void skipsAckWhenFailurePersistenceFails() {
        doThrow(new RuntimeException("biz error")).when(dispatcher).dispatch(any());
        doThrow(new RuntimeException("redis down")).when(zSetOps).add(any(), any(), anyDouble());
        doThrow(new RuntimeException("redis down")).when(listOps).leftPush(any(), any());

        String streamKey = LiliMessageTemplate.STREAM_PREFIX + "lili_member_topic";
        RecordId recordId = RecordId.of("1700000000003-0");
        QueueMessage msg = new QueueMessage("lili_member_topic", "MEMBER_WITHDRAWAL", "{}".getBytes(StandardCharsets.UTF_8));

        consumer.processRecord(streamKey, recordId, JSON.toJSONString(msg));

        verify(streamOps, never()).acknowledge(anyString(), anyString(), any(RecordId[].class));
        verify(streamOps, never()).acknowledge(eq(streamKey), eq(RedisQueueConsumer.CONSUMER_GROUP), eq(recordId));
    }
}
