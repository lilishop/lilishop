package cn.lili.message.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;

/**
 * 死信队列单条消息详情视图对象。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
public class DeadLetterMessageVO {

    @Schema(description = "消息唯一标识 UUID，非法原始记录时可能为空")
    private String messageId;

    @Schema(description = "原业务主题名称")
    private String topic;

    @Schema(description = "原业务事件标签")
    private String tag;

    @Schema(description = "进入死信前的累计自动重试次数")
    private Integer retryCount;

    @Schema(description = "累计运维人工重放次数")
    private Integer replayCount;

    @Schema(description = "最近一次消费失败的异常摘要")
    private String lastError;

    @Schema(description = "进入死信队列的时间戳（Unix 毫秒）")
    private Long failedAt;

    @Schema(description = "UTF-8 解码后的业务负载预览（最多截取前 2000 字符）")
    private String bodyPreview;

    @Schema(description = "原始死信记录是否为合法的 QueueMessage JSON")
    private boolean rawValid;
}
