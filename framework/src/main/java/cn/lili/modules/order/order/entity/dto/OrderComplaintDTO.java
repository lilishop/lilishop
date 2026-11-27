package cn.lili.modules.order.order.entity.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.validation.constraints.NotBlank;
import jakarta.validation.constraints.Size;
import lombok.Data;

/**
 * 交易投诉DTO
 *
 * @author Bulbasaur
 * @since 2021/1/7 19:39
 */
@Data
public class OrderComplaintDTO {

    @NotBlank
    @Size(max = 255)
    @Schema(description = "投诉主题")
    private String complainTopic;

    @NotBlank
    @Size(max = 255)
    @Schema(description = "投诉内容")
    private String content;

    @Schema(description = "投诉凭证图片")
    private String images;

    @NotBlank
    @Size(max = 64)
    @Schema(description = "关联li_after_sale.sn，仅允许投诉当前买家被商家拒绝或终止的售后单")
    private String afterSaleSn;
}
