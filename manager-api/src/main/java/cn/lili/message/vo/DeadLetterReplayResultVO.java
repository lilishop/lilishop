package cn.lili.message.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.util.List;

/**
 * 死信批量重放结果视图对象。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
public class DeadLetterReplayResultVO {

    @Schema(description = "本次请求尝试重放的总条数")
    private int requested;

    @Schema(description = "原子重放成功并重新投递回 Stream 的条数")
    private int replayed;

    @Schema(description = "未命中（已被消费/删除或不存在）的条数")
    private int notFound;

    @Schema(description = "因缺少合法 topic 或格式损坏而跳过的条数")
    private int invalid;

    @Schema(description = "成功重放的消息 ID 列表")
    private List<String> replayedIds;

    @Schema(description = "未命中或跳过的消息 ID 列表")
    private List<String> skippedIds;
}
