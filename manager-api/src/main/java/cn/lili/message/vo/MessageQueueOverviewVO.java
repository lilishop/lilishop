package cn.lili.message.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.util.List;

/**
 * Redis Stream 异步消息队列运行概览视图对象。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
public class MessageQueueOverviewVO {

    @Schema(description = "各业务主题 Stream 长度与 Pending 未确认数明细")
    private List<StreamQueueStatsVO> streams;

    @Schema(description = "延时队列 lili:mq:delayed 待到期消息总数")
    private long delayedCount;

    @Schema(description = "死信队列 lili:mq:failed 积压总数")
    private long deadLetterCount;

    @Schema(description = "当前实例发送端内存待补偿消息条数")
    private int pendingCompensationCount;

    @Schema(description = "当前实例发送端因补偿队列达到容量上限累计丢弃的消息条数")
    private long droppedCompensationCount;

    /**
     * 单条业务 Stream 队列运行指标视图对象。
     *
     * @author Bulbasaur
     * @since 2026-12-07
     */
    @Data
    @Builder
    @NoArgsConstructor
    @AllArgsConstructor
    public static class StreamQueueStatsVO {

        @Schema(description = "业务主题名称")
        private String topic;

        @Schema(description = "对应的 Redis Stream Key")
        private String streamKey;

        @Schema(description = "Stream 当前保留记录总条数（XLEN）")
        private long length;

        @Schema(description = "消费者组尚未 XACK 的 Pending 消息条数")
        private long pendingCount;
    }
}
