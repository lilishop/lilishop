package cn.lili.modules.finance.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 平台经营周期报表行。
 * <p>
 * 数据来源于 {@code li_store_flow} 按周期聚合，商家应结（storeSettlementTotal）
 * 使用 bill_price 净额，与结算单公式一致。
 */
@Data
@Schema(description = "平台经营周期报表")
public class PlatformPeriodReportVO {

    @Schema(description = "报表日期/月份")
    private String period;

    @Schema(description = "成交GMV（支付流水）（元）")
    private BigDecimal gmv;

    @Schema(description = "退款金额（元）")
    private BigDecimal refundAmount;

    @Schema(description = "净GMV（元）")
    private BigDecimal netGmv;

    @Schema(description = "平台佣金收入（元）")
    private BigDecimal commissionIncome;

    @Schema(description = "退佣返还（元）")
    private BigDecimal refundCommission;

    @Schema(description = "平台优惠券补贴（元）")
    private BigDecimal couponSubsidy;

    @Schema(description = "退券补贴返还（元）")
    private BigDecimal refundCouponSubsidy;

    @Schema(description = "礼品卡补贴（元）")
    private BigDecimal giftCardSubsidy;

    @Schema(description = "平台承担的抽奖商品结算金额（元），不计入用户现金实付")
    private BigDecimal lotterySettlementPrice = BigDecimal.ZERO;

    @Schema(description = "退礼品卡补贴（元）")
    private BigDecimal refundGiftCardSubsidy;

    @Schema(description = "积分补贴（元）")
    private BigDecimal pointSubsidy;

    @Schema(description = "退积分补贴（元）")
    private BigDecimal refundPointSubsidy;

    @Schema(description = "砍价补贴（元）")
    private BigDecimal kanjiaSubsidy;

    @Schema(description = "退砍价补贴（元）")
    private BigDecimal refundKanjiaSubsidy;

    @Schema(description = "分销支出（元）")
    private BigDecimal distributionExpense;

    @Schema(description = "退分销返还（元）")
    private BigDecimal refundDistribution;

    @Schema(description = "商家应结合计（元）")
    private BigDecimal storeSettlementTotal;
}
