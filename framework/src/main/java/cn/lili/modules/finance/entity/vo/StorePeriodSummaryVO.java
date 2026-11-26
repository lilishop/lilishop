package cn.lili.modules.finance.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 商家端本店周期汇总
 */
@Data
@Schema(description = "店铺周期财务汇总")
public class StorePeriodSummaryVO {

    @Schema(description = "店铺名称")
    private String storeName;

    @Schema(description = "订单实付（元）")
    private BigDecimal orderPrice;

    @Schema(description = "退款金额（元）")
    private BigDecimal refundPrice;

    @Schema(description = "平台服务费（元）")
    private BigDecimal commissionPrice;

    @Schema(description = "分销佣金（元）")
    private BigDecimal distributionCommission;

    @Schema(description = "平台券补贴（元）")
    private BigDecimal siteCouponCommission;

    @Schema(description = "礼品卡补贴（元）")
    private BigDecimal giftCardSubsidy;

    @Schema(description = "平台承担的抽奖商品结算金额（元）")
    private BigDecimal lotterySettlementPrice = BigDecimal.ZERO;

    @Schema(description = "应结金额（元）")
    private BigDecimal billPrice;
}
