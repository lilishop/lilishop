package cn.lili.modules.order.order.entity.dto;

import java.math.BigDecimal;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

/**
 * 流水-实际分账DTO
 */
@Data
public class StoreFlowProfitSharingDTO {
    @Schema(description = "平台获取金额，单位元")
    private BigDecimal platformPrice;
    @Schema(description = "店铺获取金额，单位元")
    private BigDecimal storePrice;
    @Schema(description = "分销员获取金额，单位元")
    private BigDecimal distributionPrice;
    @Schema(description = "合计金额（剩余金额），单位元")
    private BigDecimal price;
    @Schema(description = "补差金额，单位元")
    private BigDecimal subsidies;
}
