package cn.lili.modules.order.aftersale.entity.dto;

import java.math.BigDecimal;


import cn.lili.modules.promotion.entity.dos.BasePromotions;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.List;

/**
 * 商城退款流水
 *
 * @author Chopper
 * @since 2020/11/17 7:25 下午
 */
@Data
public class AfterSalePriceDetailDTO implements Serializable {


    private static final long serialVersionUID = 8808470688518188146L;
    @Schema(description = "商品总金额（商品原价），单位元")
    private BigDecimal goodsPrice;

    @Schema(description = "配送费，单位元")
    private BigDecimal freightPrice;

    //============discount price============

    @Schema(description = "支付积分")
    private Integer payPoint;

    @Schema(description = "优惠金额，单位元")
    private BigDecimal discountPrice;

    @Schema(description = "优惠券金额，单位元")
    private BigDecimal couponPrice;

    //===========end discount price =============


    //=========distribution==========

    @Schema(description = "单品分销返现支出，单位元")
    private BigDecimal distributionCommission;


    @Schema(description = "平台收取交易佣金，单位元")
    private BigDecimal platFormCommission;

    //=========end distribution==========


    //========= platform coupon==========

    @Schema(description = "平台优惠券 使用金额，单位元")
    private BigDecimal siteCouponPrice;

    @Schema(description = "站点优惠券佣金比例")
    private Double siteCouponPoint;

    @Schema(description = "站点优惠券佣金，单位元")
    private BigDecimal siteCouponCommission;
    //=========end platform coupon==========

    @Schema(description = "流水金额(入账 出帐金额) = goodsPrice - discountPrice - couponPrice，单位元")
    private BigDecimal flowPrice;

    @Schema(description = "最终结算金额 = flowPrice - platFormCommission - distributionCommission，单位元")
    private BigDecimal billPrice;

    @Schema(description = "参与的促销活动")
    private List<BasePromotions> joinPromotion;


    public AfterSalePriceDetailDTO() {
        goodsPrice = BigDecimal.ZERO;
        freightPrice = BigDecimal.ZERO;

        payPoint = 0;
        discountPrice = BigDecimal.ZERO;

        distributionCommission = BigDecimal.ZERO;
        platFormCommission = BigDecimal.ZERO;

        siteCouponPrice = BigDecimal.ZERO;
        siteCouponPoint = 0d;
        siteCouponCommission = BigDecimal.ZERO;

        flowPrice = BigDecimal.ZERO;
        billPrice = BigDecimal.ZERO;

        joinPromotion = new ArrayList<>();
    }

}
