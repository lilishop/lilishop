package cn.lili.modules.order.order.entity.dto;


import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.promotion.entity.vos.PromotionSkuVO;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.List;

/**
 * 商品项、店铺订单及交易层级共用的价格明细，承载金额计算结果、优惠来源及下单规则快照。
 * 金额单位均为元，积分单位为分值，比例字段使用百分数或折数时分别说明。
 * 多数金额setter会立即重算派生金额；汇总方法累加已计算结果，不累加比例或覆盖来源快照。
 * 金额字段全程使用十进制；比例字段后续随配置链路迁移，重算保持旧逐项落位口径。
 *
 * @author Chopper
 * @since 2020/11/17 7:25 下午
 */
@Data
public class PriceDetailDTO implements Serializable {


    private static final long serialVersionUID = 8808470688518188146L;
    @Schema(description = "订单或商品项原始总金额，单位元，用于改价及优惠展示；读取为0时回退到当前流水金额。")
    private BigDecimal originalPrice;

    @Schema(description = "当前层级商品总金额基数，单位元；会员优惠计入discountPrice，不能同时从此基数重复扣减。")
    private BigDecimal goodsPrice;

    @Schema(description = "当前层级配送费用，单位元，计入买家实付金额。")
    private BigDecimal freightPrice;

    //============discount price============

    @Schema(description = "购买积分兑换商品所支付的积分数量，不是购物赠送积分，不直接作为现金金额计算。")
    private Long payPoint;

    @Schema(description = "活动优惠合计，单位元，包含付费会员商品优惠；优惠券金额另存couponPrice，不能在此重复累计。")
    private BigDecimal discountPrice;

    @Schema(description = "逐项优惠来源明细，记录促销类型、来源主键及涉及商品；随商品项逐层汇总。")
    private List<DiscountPriceItem> discountPriceDetail;

    @Schema(description = "优惠券实际抵扣合计，单位元，包含适用的平台券及商家券抵扣。")
    private BigDecimal couponPrice;

    @Schema(description = "礼品卡抵扣金额，单位元；减少现金实付，商家结算及平台佣金计算时补回；历史空值读取为0")
    private BigDecimal giftCardPrice;

    @Schema(description = "平台承担的付费会员商品优惠，单位元；已计入discountPrice，商家结算基数补回；逐项汇总，历史缺失或空值读取为0，写入不单独触发重算")
    private BigDecimal paidMemberSubsidy = BigDecimal.ZERO;
    /**
     * 读取平台会员补贴，兼容历史价格JSON缺失或显式null。
     *
     * @return 会员补贴金额，单位元，空值为0
     */
    public BigDecimal getPaidMemberSubsidy() { return paidMemberSubsidy == null ? BigDecimal.ZERO : paidMemberSubsidy; }

    //===========end discount price =============


    //=========distribution==========

    @Schema(description = "当前层级的分销佣金支出，单位元，从商家结算金额中扣除。")
    private BigDecimal distributionCommission;


    @Schema(description = "平台交易佣金来源快照：CATEGORY按商品分类，STORE按店铺统一比例；下单渲染时冻结，历史订单缺失时按CATEGORY兼容")
    private String platFormCommissionMode;

    @Schema(description = "平台交易佣金比例，单位百分数，例如10表示10%；按现金实付加礼品卡及会员补贴的基数计佣。")
    private Double platFormCommissionPoint;


    @Schema(description = "平台交易佣金金额，单位元；佣金比例大于0时由结算基数乘比例再除100计算。")
    private BigDecimal platFormCommission;

    //=========end distribution==========


    //========= platform coupon==========

    @Schema(description = "实际使用的平台优惠券金额，单位元，是couponPrice中的平台券部分，不能再单独扣减实付。")
    private BigDecimal siteCouponPrice;

    @Schema(description = "平台优惠券的商家承担比例，单位百分数，来自优惠券storeCommission；例如20表示商家承担20%。 与StoreFlow中经100减本比例得到的平台承担比例区分使用。")
    private Double siteCouponPoint;

    @Schema(description = "平台券按商家承担比例派生的承担金额，单位元；此DTO内与StoreFlow的平台承担金额口径不同。 当前两个关联setter的公式不一致，具体行为见对应方法，需统一后才可作为稳定的计算依据。")
    private BigDecimal siteCouponCommission;
    //=========end platform coupon==========

    //========= update price ==========

    @Schema(description = "订单人工改价差额，单位元，正数加价、负数减价，不是修改后的订单总金额。")
    private BigDecimal updatePrice;

    //=========end update price==========

    @Schema(description = "现金流水金额，单位元，由商品金额加运费减活动优惠、优惠券、礼品卡，再加人工改价差额计算。 会员补贴已包含在活动优惠中，不再次扣减；公开读取时空值或非正数按0返回。")
    private BigDecimal flowPrice;

    @Schema(description = "特殊活动指定的商家结算金额，单位元；大于0时优先作为最终结算额，不按普通佣金公式计算。")
    private BigDecimal settlementPrice;

    @Schema(description = "最终商家结算金额，单位元；普通订单为现金实付加礼品卡、会员补贴后减平台及分销佣金。 特殊指定结算金额大于0时取settlementPrice。")
    private BigDecimal billPrice;

    @Schema(description = "当前商品项参与的促销活动及活动主键列表，供促销校验和库存检查使用；金额汇总不合并此列表。")
    private List<PromotionSkuVO> joinPromotion;


    /**
     * 以单条优惠明细替换整个明细列表，而非追加。
     *
     * @param discountPriceItem 需要保留的单条优惠来源
     */
    public void setDiscountPriceItem(DiscountPriceItem discountPriceItem) {
        List<DiscountPriceItem> discountPriceItems = new ArrayList<>();
        discountPriceItems.add(discountPriceItem);
        this.discountPriceDetail = discountPriceItems;
    }

    /**
     * 追加一条优惠来源明细，不直接修改优惠合计或重算金额。
     *
     * @param discountPriceItem 待追加的优惠明细
     */
    public void addDiscountPriceItem(DiscountPriceItem discountPriceItem) {
        discountPriceDetail.add(discountPriceItem);
    }


    /**
     * 读取原始总金额，原值为0时回退当前流水金额，负数按0返回。
     *
     * @return 当前层级原始总金额，单位元
     */
    public BigDecimal getOriginalPrice() {
        if (originalPrice.signum() == 0) {
            return flowPrice;
        }
        if (originalPrice.signum() < 0) {
            return BigDecimal.ZERO;
        }
        return originalPrice;
    }

    /**
     * 初始化金额、积分及比例为0，创建优惠与促销明细列表。
     * 平台会员补贴初始化为0，供后续会员价计算时写入。
     */
    public PriceDetailDTO() {
        originalPrice = BigDecimal.ZERO;
        goodsPrice = BigDecimal.ZERO;
        freightPrice = BigDecimal.ZERO;

        payPoint = 0L;
        discountPrice = BigDecimal.ZERO;
        couponPrice = BigDecimal.ZERO;
        giftCardPrice = BigDecimal.ZERO;

        distributionCommission = BigDecimal.ZERO;
        platFormCommissionPoint = 0d;
        platFormCommission = BigDecimal.ZERO;

        siteCouponPrice = BigDecimal.ZERO;
        siteCouponPoint = 0d;
        siteCouponCommission = BigDecimal.ZERO;

        updatePrice = BigDecimal.ZERO;

        flowPrice = BigDecimal.ZERO;
        billPrice = BigDecimal.ZERO;
        settlementPrice = BigDecimal.ZERO;

        discountPriceDetail = new ArrayList<>();

        joinPromotion = new ArrayList<>();
    }


    /**
     * 设置人工改价差额并重新计算现金实付、佣金和结算金额。
     *
     * @param updatePrice 改价差额，单位元，正数加价、负数减价
     */
    public void setUpdatePrice(BigDecimal updatePrice) {
        this.updatePrice = updatePrice;
        this.recount();
    }


    /**
     * 计算商家结算及平台交易佣金计费基数，补回平台承担的礼品卡及会员商品优惠。
     *
     * @return 现金流水加礼品卡抵扣加会员补贴，单位元
     */
    private BigDecimal commissionSettlementBase() {
        BigDecimal giftCard = giftCardPrice != null ? giftCardPrice : BigDecimal.ZERO;
        return sumMoney(flowPrice, giftCard, getPaidMemberSubsidy());
    }

    /**
     * 按当前字段重新计算现金流水、平台交易佣金及最终商家结算金额。
     * 实付为商品金额加运费减活动优惠、券及礼品卡，再加改价差额；佣金基数补回礼品卡与会员补贴。
     * 佣金比例大于0时重算佣金，特殊结算金额大于0时直接使用该金额；此方法不重新计算优惠分摊。
     */
    public void recount() {
        //流水金额(入账 出帐金额) = goodsPrice + freight - discountPrice - couponPrice - giftCardPrice + updatePrice
        this.flowPrice = subtractMoney(
                sumMoney(goodsPrice, freightPrice),
                sumMoney(discountPrice,
                        couponPrice != null ? couponPrice : BigDecimal.ZERO,
                        giftCardPrice != null ? giftCardPrice : BigDecimal.ZERO));
        if (updatePrice.signum() != 0) {
            flowPrice = sumMoney(flowPrice, updatePrice);
        }

        BigDecimal settlementBase = commissionSettlementBase();

        // 平台佣金按结算计费基数计算（礼品卡全额抵扣时 flowPrice 为 0，仍可按订单原金额计佣）
        if (platFormCommissionPoint != null && getPlatFormCommissionPoint() > 0) {
            BigDecimal commissionProduct = CurrencyUtil.scaleMoney(settlementBase.multiply(BigDecimal.valueOf(platFormCommissionPoint)),
                    RoundingMode.HALF_UP);
            platFormCommission = CurrencyUtil.divDecimal(commissionProduct, new BigDecimal("100"), 2, RoundingMode.HALF_UP);
        }

        //如果结算信息包含结算金额，则最终结算金额直接等于该交易 平台与商户的结算金额
        if (settlementPrice.signum() > 0) {
            billPrice = settlementPrice;
        } else {
            // 普通订单：商家结算 = 计费基数 - 平台佣金 - 分销佣金
            billPrice = subtractMoney(settlementBase, platFormCommission,
                    distributionCommission);
        }
    }

    /**
     * 累加一份已经计算完成的下级价格明细，不重新按汇总比例计算佣金。
     * 金额、支付积分及会员补贴求和，优惠明细追加；平台券比例取本次入参值。
     * 只汇总金额，不将优惠明细中的促销标识直接合并为单一来源。
     *
     * @param priceDetailDTO 已计算完成的商品项或店铺价格明细
     */
    public void increase(PriceDetailDTO priceDetailDTO) {

        originalPrice = sumMoney(originalPrice, priceDetailDTO.getOriginalPrice());
        goodsPrice = sumMoney(goodsPrice, priceDetailDTO.getGoodsPrice());
        freightPrice = sumMoney(freightPrice, priceDetailDTO.getFreightPrice());

        payPoint = payPoint + priceDetailDTO.getPayPoint();
        discountPrice = sumMoney(discountPrice, priceDetailDTO.getDiscountPrice());
        couponPrice = sumMoney(couponPrice, priceDetailDTO.getCouponPrice());
        giftCardPrice = sumMoney(giftCardPrice, priceDetailDTO.getGiftCardPrice());
        paidMemberSubsidy = sumMoney(getPaidMemberSubsidy(), priceDetailDTO.getPaidMemberSubsidy());

        distributionCommission = sumMoney(distributionCommission, priceDetailDTO.getDistributionCommission());
        platFormCommission = sumMoney(platFormCommission, priceDetailDTO.getPlatFormCommission());

        siteCouponPrice = sumMoney(siteCouponPrice, priceDetailDTO.getSiteCouponPrice());
        //平台优惠券一笔交易只有一个，所以这里直接移值就好了
        siteCouponPoint = priceDetailDTO.getSiteCouponPoint();
        siteCouponCommission = sumMoney(siteCouponCommission, priceDetailDTO.getSiteCouponCommission());

        updatePrice = sumMoney(updatePrice, priceDetailDTO.getUpdatePrice());

        flowPrice = sumMoney(flowPrice, priceDetailDTO.getFlowPrice());
        billPrice = sumMoney(billPrice, priceDetailDTO.getBillPrice());
        settlementPrice = sumMoney(settlementPrice, priceDetailDTO.getSettlementPrice());

        discountPriceDetail.addAll(priceDetailDTO.getDiscountPriceDetail());

    }

    /**
     * 依次累加多份价格明细，保留各商品项已经计算的舍入结果。
     * 不会清空当前值，重复传入同一批数据会重复累加。
     *
     * @param priceDetailDTOS 待汇总的下级价格明细列表
     */
    public void accumulationPriceDTO(List<PriceDetailDTO> priceDetailDTOS) {
        for (PriceDetailDTO price : priceDetailDTOS) {
            this.increase(price);
        }
    }


    /**
     * 读取商品总金额，空值或非正数按0返回。
     *
     * @return 商品总金额，单位元
     */
    public BigDecimal getGoodsPrice() {
        if (goodsPrice == null || goodsPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return goodsPrice;
    }

    /**
     * 读取配送费用，空值或非正数按0返回。
     *
     * @return 配送费用，单位元
     */
    public BigDecimal getFreightPrice() {
        if (freightPrice == null || freightPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return freightPrice;
    }

    /**
     * 读取积分兑换商品所支付的积分，空值或非正数按0返回。
     *
     * @return 支付积分数量
     */
    public Long getPayPoint() {
        if (payPoint == null || payPoint <= 0) {
            return 0L;
        }
        return payPoint;
    }

    /**
     * 读取活动优惠金额，空值或非正数按0返回。
     *
     * @return 活动优惠金额，单位元
     */
    public BigDecimal getDiscountPrice() {
        if (discountPrice == null || discountPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return discountPrice;
    }

    /**
     * 读取优惠券抵扣金额，空值或非正数按0返回。
     *
     * @return 优惠券抵扣金额，单位元
     */
    public BigDecimal getCouponPrice() {
        if (couponPrice == null || couponPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return couponPrice;
    }

    /**
     * 读取礼品卡抵扣金额，空值或非正数按0返回。
     *
     * @return 礼品卡抵扣金额，单位元
     */
    public BigDecimal getGiftCardPrice() {
        if (giftCardPrice == null || giftCardPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return giftCardPrice;
    }

    /**
     * 读取分销佣金支出，空值或非正数按0返回。
     *
     * @return 分销佣金支出，单位元
     */
    public BigDecimal getDistributionCommission() {
        if (distributionCommission == null || distributionCommission.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return distributionCommission;
    }

    /**
     * 读取平台交易佣金，空值或非正数按0返回。
     *
     * @return 平台交易佣金，单位元
     */
    public BigDecimal getPlatFormCommission() {
        if (platFormCommission == null || platFormCommission.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return platFormCommission;
    }

    /**
     * 读取平台优惠券抵扣金额，空值或非正数按0返回。
     *
     * @return 平台优惠券抵扣金额，单位元
     */
    public BigDecimal getSiteCouponPrice() {
        if (siteCouponPrice == null || siteCouponPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return siteCouponPrice;
    }

    /**
     * 读取平台券商家承担比例，空值或非正数按0返回。
     *
     * @return 商家承担百分数，例如20表示20%
     */
    public Double getSiteCouponPoint() {
        if (siteCouponPoint == null || siteCouponPoint <= 0) {
            return 0D;
        }
        return siteCouponPoint;
    }

    /**
     * 读取当前DTO口径的平台券承担金额，空值或非正数按0返回。
     *
     * @return 当前DTO口径的平台券承担金额，单位元
     */
    public BigDecimal getSiteCouponCommission() {
        if (siteCouponCommission == null || siteCouponCommission.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return siteCouponCommission;
    }


    /**
     * 读取现金流水金额，空值或非正数按0返回。
     *
     * @return 现金流水金额，单位元
     */
    public BigDecimal getFlowPrice() {
        if (flowPrice == null || flowPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return flowPrice;
    }

    /**
     * 读取特殊指定结算金额，空值或非正数按0返回。
     *
     * @return 特殊指定结算金额，单位元
     */
    public BigDecimal getSettlementPrice() {
        if (settlementPrice == null || settlementPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return settlementPrice;
    }

    /**
     * 读取最终商家结算金额，空值或非正数按0返回。
     *
     * @return 最终商家结算金额，单位元
     */
    public BigDecimal getBillPrice() {
        if (billPrice == null || billPrice.signum() <= 0) {
            return BigDecimal.ZERO;
        }
        return billPrice;
    }

    /**
     * 读取人工改价差额，空值按0返回，保留负数减价。
     *
     * @return 改价差额，单位元
     */
    public BigDecimal getUpdatePrice() {
        if (updatePrice == null) {
            return BigDecimal.ZERO;
        }
        return updatePrice;
    }


    /**
     * 设置平台券抵扣金额，并在承担比例非0时计算对应承担金额。
     * 当前实现为金额直接乘百分数，未除100，与setSiteCouponPoint的公式不一致。
     * 本方法不调用金额重算，后续需要统一两个入口的比例单位与计算规则。
     *
     * @param siteCouponPrice 平台优惠券实际抵扣金额，单位元
     */
    public void setSiteCouponPrice(BigDecimal siteCouponPrice) {
        this.siteCouponPrice = siteCouponPrice;

        if (siteCouponPoint != null && siteCouponPoint != 0) {
            this.siteCouponCommission = CurrencyUtil.scaleMoney(siteCouponPrice.multiply(BigDecimal.valueOf(siteCouponPoint)), RoundingMode.HALF_UP);
        }
    }

    /**
     * 设置平台券商家承担比例，并按平台券金额乘比例除100计算承担金额。
     * 比例为0时当前实现保留旧承担金额；本方法不调用整体价格重算。
     *
     * @param siteCouponPoint 商家承担比例，单位百分数，例如20表示20%
     */
    public void setSiteCouponPoint(Double siteCouponPoint) {
        this.siteCouponPoint = siteCouponPoint;

        if (siteCouponPoint != null && siteCouponPoint != 0) {
            this.siteCouponCommission = CurrencyUtil.divDecimal(CurrencyUtil.scaleMoney(
                    siteCouponPrice.multiply(BigDecimal.valueOf(siteCouponPoint)), RoundingMode.HALF_UP),
                    new BigDecimal("100"), 2, RoundingMode.HALF_UP);
        }
    }


    /**
     * 设置商品金额基数并重算现金流水、佣金和结算金额。
     *
     * @param goodsPrice 商品金额，单位元，会员补贴不能在此重复扣减
     */
    public void setGoodsPrice(BigDecimal goodsPrice) {
        this.goodsPrice = goodsPrice;
        this.recount();
    }

    /**
     * 设置配送费用并重算派生金额。
     *
     * @param freightPrice 配送费用，单位元
     */
    public void setFreightPrice(BigDecimal freightPrice) {
        this.freightPrice = freightPrice;
        this.recount();
    }

    /**
     * 设置积分兑换商品的支付积分，不参与现金金额重算。
     *
     * @param payPoint 支付积分数量
     */
    public void setPayPoint(Long payPoint) {
        this.payPoint = payPoint;
    }

    /**
     * 设置活动优惠合计，限制券与活动优惠组合后重算派生金额。
     *
     * @param discountPrice 活动优惠总额，单位元，包含会员商品优惠
     */
    public void setDiscountPrice(BigDecimal discountPrice) {
        this.discountPrice = discountPrice;
        promotionPriceHandler();
        this.recount();
    }

    /**
     * 设置优惠券抵扣合计，执行优惠金额限制后重算派生金额。
     *
     * @param couponPrice 优惠券实际抵扣总额，单位元
     */
    public void setCouponPrice(BigDecimal couponPrice) {
        this.couponPrice = couponPrice;
        promotionPriceHandler();
        this.recount();
    }

    /**
     * 设置礼品卡抵扣并重算派生金额，结算基数中补回该平台承担金额。
     *
     * @param giftCardPrice 礼品卡抵扣金额，单位元
     */
    public void setGiftCardPrice(BigDecimal giftCardPrice) {
        this.giftCardPrice = giftCardPrice;
        this.recount();
    }

    /**
     * 按旧金额工具的逐项HALF_UP落位规则累加，避免类型迁移改变成交及结算口径。
     * 不将null自动补0，历史空值兼容由对应字段读取或重算入口负责。
     *
     * @param amounts 待累加金额，单位元，不得为null或包含null
     * @return 两位小数合计，单位元；空列表返回0
     */
    private static BigDecimal sumMoney(BigDecimal... amounts) {
        return CurrencyUtil.addMoney(amounts);
    }

    /**
     * 按旧规则逐项扣减后HALF_UP保留两位，允许负中间值以维持改价和优惠计算行为。
     *
     * @param amount 被减金额，单位元
     * @param deductions 扣减金额，单位元，不得包含null
     * @return 逐项落位后的差额，单位元
     */
    private static BigDecimal subtractMoney(BigDecimal amount, BigDecimal... deductions) {
        return CurrencyUtil.subMoney(amount, deductions);
    }

    /**
     * 在商品金额已就绪时检查活动优惠与券抵扣之和，超过商品金额则调整券抵扣金额。
     * 调整会再次调用券金额setter；当前逻辑未单独限制活动优惠本身超过商品金额的场景。
     */
    private void promotionPriceHandler() {
        if (couponPrice == null || discountPrice == null) {
            return;
        }
        // goodsPrice 未就绪时跳过（如 JSON 反序列化时 couponPrice 先于 goodsPrice 赋值）
        if (goodsPrice == null || goodsPrice.signum() <= 0) {
            return;
        }
        //如果订单优惠总额>商品金额，则处理一下数据，使得两数相加<=商品金额
        if (sumMoney(couponPrice, discountPrice).compareTo(goodsPrice) > 0) {
            couponPrice = subtractMoney(goodsPrice, discountPrice);
            this.setCouponPrice(couponPrice);
        }
    }

    /**
     * 设置分销佣金支出并重算最终商家结算金额。
     *
     * @param distributionCommission 分销佣金，单位元
     */
    public void setDistributionCommission(BigDecimal distributionCommission) {
        this.distributionCommission = distributionCommission;
        this.recount();
    }

    /**
     * 设置平台交易佣金百分比，并按当前结算基数重算佣金与商家结算。
     *
     * @param platFormCommissionPoint 佣金比例，单位百分数，例如10表示10%
     */
    public void setPlatFormCommissionPoint(Double platFormCommissionPoint) {
        this.platFormCommissionPoint = platFormCommissionPoint;
        this.recount();
    }

    /**
     * 写入平台佣金后重算；当佣金比例大于0时会按比例覆盖本次传入值。
     *
     * @param platFormCommission 平台交易佣金金额，单位元
     */
    public void setPlatFormCommission(BigDecimal platFormCommission) {
        this.platFormCommission = platFormCommission;
        this.recount();
    }

    /**
     * 设置平台券承担金额并触发整体金额重算，该字段不直接参与当前recount公式。
     *
     * @param siteCouponCommission 当前DTO口径的平台券承担金额，单位元
     */
    public void setSiteCouponCommission(BigDecimal siteCouponCommission) {
        this.siteCouponCommission = siteCouponCommission;
        this.recount();
    }

    /**
     * 写入流水金额后立即按当前组成字段重算，本次传入值会被recount覆盖。
     *
     * @param flowPrice 传入的现金流水金额，单位元
     */
    public void setFlowPrice(BigDecimal flowPrice) {
        this.flowPrice = flowPrice;
        this.recount();
    }

    /**
     * 设置特殊指定结算金额并重算；大于0时优先使用该金额作为商家结算。
     *
     * @param settlementPrice 特殊活动约定结算金额，单位元
     */
    public void setSettlementPrice(BigDecimal settlementPrice) {
        this.settlementPrice = settlementPrice;
        this.recount();
    }

    /**
     * 写入商家结算额后立即重算，本次传入值会被当前结算规则覆盖。
     *
     * @param billPrice 传入的商家结算金额，单位元
     */
    public void setBillPrice(BigDecimal billPrice) {
        this.billPrice = billPrice;
        this.recount();
    }
}
