package cn.lili.message.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.util.List;

/**
 * 死信队列分页查询结果视图对象。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
public class DeadLetterPageVO {

    @Schema(description = "符合条件的死信总条数")
    private long total;

    @Schema(description = "当前页码（从 1 开始）")
    private int pageNumber;

    @Schema(description = "每页条数（1-100）")
    private int pageSize;

    @Schema(description = "当前页死信消息列表（按最新进入死信倒序）")
    private List<DeadLetterMessageVO> records;
}
