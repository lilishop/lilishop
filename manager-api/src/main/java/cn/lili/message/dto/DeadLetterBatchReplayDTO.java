package cn.lili.message.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.validation.constraints.Max;
import jakarta.validation.constraints.Min;
import jakarta.validation.constraints.Size;
import lombok.Data;

import java.util.List;

/**
 * 死信批量重放请求参数（支持按消息 ID 列表或按主题批量重放，单次上限 100 条）。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
@Data
public class DeadLetterBatchReplayDTO {

    @Schema(description = "指定要重放的消息 ID 列表（单次最多 100 条；与 topic 二选一，优先按 messageIds 执行）")
    @Size(max = 100, message = "单次最多批量重放 100 条死信消息")
    private List<String> messageIds;

    @Schema(description = "按业务主题批量重放（当 messageIds 为空时生效，例如 lili_order_topic）")
    private String topic;

    @Schema(description = "按 topic 重放时的单次条数上限（1-100，默认 50）")
    @Min(value = 1, message = "批量重放上限至少为 1")
    @Max(value = 100, message = "单次批量重放上限不能超过 100")
    private Integer limit = 50;
}
