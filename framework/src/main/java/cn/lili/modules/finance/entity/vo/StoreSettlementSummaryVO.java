package cn.lili.modules.finance.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 店铺结算汇总
 */
@Data
@Schema(description = "店铺结算汇总")
public class StoreSettlementSummaryVO {

    @Schema(description = "店铺ID")
    private String storeId;

    @Schema(description = "店铺名称")
    private String storeName;

    @Schema(description = "订单实付合计（元）")
    private BigDecimal orderPrice;

    @Schema(description = "退款合计（元）")
    private BigDecimal refundPrice;

    @Schema(description = "平台佣金（元）")
    private BigDecimal commissionPrice;

    @Schema(description = "分销支出（元）")
    private BigDecimal distributionCommission;

    @Schema(description = "平台券补贴（元）")
    private BigDecimal siteCouponCommission;

    @Schema(description = "礼品卡补贴（元）")
    private BigDecimal giftCardSubsidy;

    @Schema(description = "平台承担的抽奖商品结算金额（元），不计入用户现金实付")
    private BigDecimal lotterySettlementPrice = BigDecimal.ZERO;

    @Schema(description = "商家应结合计（元）")
    private BigDecimal billPrice;

    @Schema(description = "已出账金额（元）")
    private BigDecimal outBillAmount;

    @Schema(description = "已对账金额（元）")
    private BigDecimal checkBillAmount;

    @Schema(description = "已付款金额（元）")
    private BigDecimal completeBillAmount;
}
