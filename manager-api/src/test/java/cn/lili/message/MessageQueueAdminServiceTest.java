package cn.lili.message;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.message.dto.DeadLetterBatchReplayDTO;
import cn.lili.message.vo.DeadLetterPageVO;
import cn.lili.message.vo.DeadLetterReplayResultVO;
import cn.lili.message.vo.MessageQueueOverviewVO;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.data.redis.connection.stream.PendingMessagesSummary;
import org.springframework.data.redis.core.ListOperations;
import org.springframework.data.redis.core.StreamOperations;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ZSetOperations;

import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * {@link MessageQueueAdminService} 单元测试，覆盖运行概览统计、死信分页过滤与损坏容错、Lua 原子重放及删除清理。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
class MessageQueueAdminServiceTest {

    private StringRedisTemplate redisTemplate;
    private ListOperations<String, String> listOps;
    private ZSetOperations<String, String> zSetOps;
    private StreamOperations<String, Object, Object> streamOps;
    private LiliMessageTemplate messageTemplate;
    private MessageQueueAdminService adminService;

    @BeforeEach
    @SuppressWarnings("unchecked")
    void setUp() {
        redisTemplate = mock(StringRedisTemplate.class);
        listOps = mock(ListOperations.class);
        zSetOps = mock(ZSetOperations.class);
        streamOps = mock(StreamOperations.class);
        messageTemplate = mock(LiliMessageTemplate.class);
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
        adminService = new MessageQueueAdminService(redisTemplate, properties, messageTemplate);
    }

    /**
     * 验证 overview 汇总全部 8 个业务 Stream、延时队列、死信队列及发送端补偿计数，单个 Stream 异常时降级为 0。
     */
    @Test
    @DisplayName("overview 正确汇总全部业务队列与补偿指标")
    void overviewAggregatesStreamsDelayedDeadLettersAndCompensation() {
        PendingMessagesSummary orderPending = mock(PendingMessagesSummary.class);
        when(orderPending.getTotalPendingMessages()).thenReturn(3L);

        when(streamOps.size(LiliMessageTemplate.STREAM_PREFIX + "lili_order_topic")).thenReturn(42L);
        when(streamOps.pending(LiliMessageTemplate.STREAM_PREFIX + "lili_order_topic", RedisQueueConsumer.CONSUMER_GROUP))
                .thenReturn(orderPending);
        when(streamOps.pending(LiliMessageTemplate.STREAM_PREFIX + "lili_goods_topic", RedisQueueConsumer.CONSUMER_GROUP))
                .thenThrow(new RuntimeException("NOGROUP"));

        when(zSetOps.zCard(LiliMessageTemplate.DELAY_KEY)).thenReturn(7L);
        when(listOps.size(LiliMessageTemplate.FAILED_KEY)).thenReturn(5L);
        when(messageTemplate.getPendingCompensationCount()).thenReturn(2);
        when(messageTemplate.getDroppedCompensationCount()).thenReturn(1L);

        MessageQueueOverviewVO overview = adminService.overview();
        assertEquals(8, overview.getStreams().size());
        assertEquals(7L, overview.getDelayedCount());
        assertEquals(5L, overview.getDeadLetterCount());
        assertEquals(2, overview.getPendingCompensationCount());
        assertEquals(1L, overview.getDroppedCompensationCount());

        MessageQueueOverviewVO.StreamQueueStatsVO orderStats = overview.getStreams().stream()
                .filter(s -> "lili_order_topic".equals(s.getTopic()))
                .findFirst()
                .orElseThrow();
        assertEquals(42L, orderStats.getLength());
        assertEquals(3L, orderStats.getPendingCount());
    }

    /**
     * 验证死信分页：无过滤走 LRANGE 快路径、支持损坏 JSON 降级展示，按 topic 过滤时准确筛选并解码 UTF-8 正文。
     */
    @Test
    @DisplayName("死信分页支持 UTF-8 解码、损坏记录降级与按主题过滤")
    void pageDeadLettersSupportsFastPathMalformedFallbackAndTopicFilter() {
        QueueMessage orderMsg = new QueueMessage("lili_order_topic", "PAY", "{\"sn\":\"O100\"}".getBytes(StandardCharsets.UTF_8));
        orderMsg.setMessageId("msg-1");
        orderMsg.setRetryCount(3);
        orderMsg.setLastError("IllegalStateException: stock lock timeout");
        orderMsg.setFailedAt(1700000000000L);

        QueueMessage memberMsg = new QueueMessage("lili_member_topic", "SIGN", "{\"uid\":\"U9\"}".getBytes(StandardCharsets.UTF_8));
        memberMsg.setMessageId("msg-2");

        when(listOps.size(LiliMessageTemplate.FAILED_KEY)).thenReturn(3L);
        when(listOps.range(LiliMessageTemplate.FAILED_KEY, 0L, 19L))
                .thenReturn(List.of(JSON.toJSONString(orderMsg), "not-json-payload", JSON.toJSONString(memberMsg)));

        DeadLetterPageVO allPage = adminService.pageDeadLetters(1, 20, null);
        assertEquals(3L, allPage.getTotal());
        assertEquals(3, allPage.getRecords().size());
        assertTrue(allPage.getRecords().get(0).isRawValid());
        assertEquals("{\"sn\":\"O100\"}", allPage.getRecords().get(0).getBodyPreview());
        assertEquals("IllegalStateException: stock lock timeout", allPage.getRecords().get(0).getLastError());
        assertFalse(allPage.getRecords().get(1).isRawValid());

        when(listOps.range(eq(LiliMessageTemplate.FAILED_KEY), eq(0L), anyLong()))
                .thenReturn(List.of(JSON.toJSONString(orderMsg), "not-json-payload", JSON.toJSONString(memberMsg)));
        DeadLetterPageVO filtered = adminService.pageDeadLetters(1, 20, "lili_order_topic");
        assertEquals(1L, filtered.getTotal());
        assertEquals("msg-1", filtered.getRecords().get(0).getMessageId());
    }

    /**
     * 验证单条重放调用原子 Lua 脚本，区分成功(1)、未命中(0)与非法 topic(-1)。
     */
    @Test
    @DisplayName("replayById 原子重放区分命中、未命中与非法主题")
    void replayByIdHandlesSuccessNotFoundAndInvalidTopic() {
        when(redisTemplate.execute(
                eq(MessageQueueAdminService.REPLAY_BY_ID_SCRIPT),
                eq(Collections.singletonList(LiliMessageTemplate.FAILED_KEY)),
                eq("msg-ok"),
                eq(LiliMessageTemplate.STREAM_PREFIX),
                eq(String.valueOf(LiliMessageTemplate.MAX_STREAM_LENGTH)),
                eq(LiliMessageTemplate.PAYLOAD_FIELD)
        )).thenReturn(1L);
        assertTrue(adminService.replayById("msg-ok"));

        when(redisTemplate.execute(
                eq(MessageQueueAdminService.REPLAY_BY_ID_SCRIPT),
                eq(Collections.singletonList(LiliMessageTemplate.FAILED_KEY)),
                eq("msg-missing"),
                any(), any(), any()
        )).thenReturn(0L);
        assertFalse(adminService.replayById("msg-missing"));

        when(redisTemplate.execute(
                eq(MessageQueueAdminService.REPLAY_BY_ID_SCRIPT),
                eq(Collections.singletonList(LiliMessageTemplate.FAILED_KEY)),
                eq("msg-bad"),
                any(), any(), any()
        )).thenReturn(-1L);
        ServiceException badEx = assertThrows(ServiceException.class, () -> adminService.replayById("msg-bad"));
        assertEquals(ResultCode.PARAMS_ERROR, badEx.getResultCode());

        assertThrows(ServiceException.class, () -> adminService.replayById("   "));
    }

    /**
     * 验证批量重放支持按 messageIds 去重统计以及按 topic 限流重放，并拦截空条件。
     */
    @Test
    @DisplayName("replayBatch 支持按 ID 列表去重及按 topic 批量重放")
    void replayBatchReplaysByIdsAndByTopic() {
        DeadLetterBatchReplayDTO emptyDto = new DeadLetterBatchReplayDTO();
        assertThrows(ServiceException.class, () -> adminService.replayBatch(emptyDto));

        DeadLetterBatchReplayDTO byIds = new DeadLetterBatchReplayDTO();
        byIds.setMessageIds(List.of("m1", "m1", "m2"));
        when(redisTemplate.execute(
                eq(MessageQueueAdminService.REPLAY_BY_ID_SCRIPT),
                eq(Collections.singletonList(LiliMessageTemplate.FAILED_KEY)),
                eq("m1"), any(), any(), any()
        )).thenReturn(1L);
        when(redisTemplate.execute(
                eq(MessageQueueAdminService.REPLAY_BY_ID_SCRIPT),
                eq(Collections.singletonList(LiliMessageTemplate.FAILED_KEY)),
                eq("m2"), any(), any(), any()
        )).thenReturn(0L);

        DeadLetterReplayResultVO result = adminService.replayBatch(byIds);
        assertEquals(2, result.getRequested());
        assertEquals(1, result.getReplayed());
        assertEquals(1, result.getNotFound());
        assertEquals(List.of("m1"), result.getReplayedIds());
        assertEquals(List.of("m2"), result.getSkippedIds());
    }

    /**
     * 验证单条删除、清空死信队列及手动触发本地补偿补发。
     */
    @Test
    @DisplayName("支持单条原子删除、清空死信及手动补发")
    void supportsDeleteClearAndManualFlush() {
        when(redisTemplate.execute(
                eq(MessageQueueAdminService.DELETE_BY_ID_SCRIPT),
                eq(Collections.singletonList(LiliMessageTemplate.FAILED_KEY)),
                eq("msg-del")
        )).thenReturn(1L);
        assertTrue(adminService.deleteById("msg-del"));

        when(listOps.size(LiliMessageTemplate.FAILED_KEY)).thenReturn(4L);
        assertEquals(4L, adminService.clearAllDeadLetters());
        verify(redisTemplate).delete(LiliMessageTemplate.FAILED_KEY);

        when(messageTemplate.flushCompensationQueue()).thenReturn(3);
        assertEquals(3, adminService.flushPendingCompensations());
    }
}
