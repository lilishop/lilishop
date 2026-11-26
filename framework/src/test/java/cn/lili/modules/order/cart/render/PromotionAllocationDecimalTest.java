package cn.lili.modules.order.cart.render;

import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.render.util.PromotionPriceUtil;
import cn.lili.modules.order.order.entity.dto.DiscountPriceItem;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;

import java.math.BigDecimal;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 公共十进制优惠分摊的舍入、末项尾差、净额封顶及历史累计口径回归测试。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class PromotionAllocationDecimalTest {

    /**
     * 三种普通优惠均保持四位比例、两位金额与传入顺序的末项承接尾差。
     *
     * @param type 优惠来源类型
     */
    @ParameterizedTest
    @EnumSource(value = PromotionTypeEnum.class, names = {"COUPON", "PLATFORM_COUPON", "FULL_DISCOUNT"})
    void allocatesLastCentToLastEligibleSku(PromotionTypeEnum type) {
        CartSkuVO first = sku("first", "1.00", "0");
        CartSkuVO second = sku("second", "1.00", "0");
        CartSkuVO last = sku("last", "1.00", "0");
        Map<String, BigDecimal> eligible = new LinkedHashMap<>();
        eligible.put("first", new BigDecimal("1.00"));
        eligible.put("second", new BigDecimal("1.00"));
        eligible.put("last", new BigDecimal("1.00"));
        TradeDTO trade = trade(first, second, last);

        PromotionPriceUtil.recountPrice(trade, eligible, new BigDecimal("0.10"), type, "activity");

        assertThat(amount(first)).isEqualByComparingTo("0.03");
        assertThat(amount(second)).isEqualByComparingTo("0.03");
        assertThat(amount(last)).isEqualByComparingTo("0.04");
        assertThat(amount(first).add(amount(second)).add(amount(last))).isEqualByComparingTo("0.10");
        for (CartSkuVO sku : trade.getSkuList()) {
            DiscountPriceItem snapshot = sku.getPriceDetailDTO().getDiscountPriceDetail().get(0);
            assertThat(snapshot.getPromotionTypeEnum()).isEqualTo(type);
            assertThat(snapshot.getPromotionId()).isEqualTo("activity");
            assertThat(snapshot.getSkuId()).isEqualTo(sku.getGoodsSku().getId());
        }
    }

    /**
     * 改变传入分摊顺序时尾差跟随末项，迁移不得擅自按SKU ID排序。
     */
    @Test
    void keepsCallerAllocationOrder() {
        CartSkuVO first = sku("first", "1.00", "0");
        CartSkuVO second = sku("second", "1.00", "0");
        CartSkuVO last = sku("last", "1.00", "0");
        Map<String, BigDecimal> eligible = new LinkedHashMap<>();
        eligible.put("last", BigDecimal.ONE);
        eligible.put("second", BigDecimal.ONE);
        eligible.put("first", BigDecimal.ONE);

        PromotionPriceUtil.recountPrice(trade(first, second, last), eligible, new BigDecimal("0.01"),
                PromotionTypeEnum.COUPON, "coupon");

        assertThat(amount(first)).isEqualByComparingTo("0.01");
        assertThat(amount(second)).isZero();
        assertThat(amount(last)).isZero();
    }

    /**
     * 立减组合现金券按剩余预算分配并封顶，零净额商品不承接优惠或尾差。
     *
     * @param type 平台券或店铺券
     */
    @ParameterizedTest
    @EnumSource(value = PromotionTypeEnum.class, names = {"COUPON", "PLATFORM_COUPON"})
    void capsCombinedCouponToRemainingBudget(PromotionTypeEnum type) {
        for (String requested : List.of("0.03", "0.10")) {
            CartSkuVO first = sku("first", "0.03", "0.01");
            CartSkuVO second = sku("second", "0.03", "0.01");
            CartSkuVO zero = sku("zero", "0.01", "0.01");
            TradeDTO trade = trade(first, second, zero);
            Map<String, BigDecimal> eligible = new LinkedHashMap<>();
            eligible.put("first", new BigDecimal("0.03"));
            eligible.put("second", new BigDecimal("0.03"));
            eligible.put("zero", new BigDecimal("0.01"));

            PromotionPriceUtil.recountPrice(trade, eligible, new BigDecimal(requested), type, "coupon");

            BigDecimal firstCoupon = couponAmount(first);
            BigDecimal secondCoupon = couponAmount(second);
            assertThat(firstCoupon).isBetween(BigDecimal.ZERO, new BigDecimal("0.02"));
            assertThat(secondCoupon).isBetween(BigDecimal.ZERO, new BigDecimal("0.02"));
            assertThat(firstCoupon.add(secondCoupon)).isEqualByComparingTo(
                    new BigDecimal(requested).min(new BigDecimal("0.04")));
            assertThat(firstCoupon).isEqualByComparingTo(requested.equals("0.03") ? "0.01" : "0.02");
            assertThat(secondCoupon).isEqualByComparingTo("0.02");
            assertThat(couponAmount(zero)).isZero();
            assertThat(zero.getPriceDetailDTO().getCouponPrice()).isZero();
        }
    }

    /**
     * 旧价格明细中不足一分的中间值仍按逐项落位求和，不能在迁移时悄悄扩大可抵扣预算。
     */
    @Test
    void preservesLegacyIntermediateRoundingBeforeBudgetCap() {
        CartSkuVO sku = sku("sku", "0.03", "0.005");
        sku.getPriceDetailDTO().setCouponPrice(java.math.BigDecimal.valueOf(0.005D));

        PromotionPriceUtil.recountPrice(trade(sku), Map.of("sku", new BigDecimal("0.03")),
                BigDecimal.ONE, PromotionTypeEnum.COUPON, "coupon");

        assertThat(couponAmount(sku)).isEqualByComparingTo("0.01");
    }

    /**
     * 保留旧普通分摊对零总额的兼容行为，不以除零异常中断零金额交易。
     */
    @Test
    void preservesZeroTotalCompatibility() {
        CartSkuVO first = sku("first", "0", "0");
        CartSkuVO second = sku("second", "0", "0");
        PromotionPriceUtil.recountPrice(trade(first, second), Map.of("first", BigDecimal.ZERO, "second", BigDecimal.ZERO),
                BigDecimal.ZERO, PromotionTypeEnum.COUPON, "coupon");
        assertThat(amount(first)).isZero();
        assertThat(amount(second)).isZero();
    }

    /**
     * 平台券保留旧累计公式和字段写入顺序，本批不把金额类型迁移混同为结算公式修正。
     */
    @Test
    void preservesLegacyPlatformCouponAccumulation() {
        CartSkuVO sku = sku("sku", "10.00", "0");
        sku.getPriceDetailDTO().setCouponPrice(java.math.BigDecimal.valueOf(2D));
        PromotionPriceUtil.recountPrice(trade(sku), Map.of("sku", new BigDecimal("10.00")),
                BigDecimal.ONE, PromotionTypeEnum.PLATFORM_COUPON, "platform");
        assertThat(sku.getPriceDetailDTO().getSiteCouponPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(3D));
        assertThat(sku.getPriceDetailDTO().getCouponPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(5D));
        assertThat(amount(sku)).isEqualByComparingTo("1.00");
    }

    /**
     * 无适用商品时不写入优惠明细。
     */
    @Test
    void doesNotApplyCouponWithoutEligibleSkus() {
        CartSkuVO sku = sku("sku", "1.00", "0");
        PromotionPriceUtil.recountPrice(trade(sku), Map.of(), new BigDecimal("0.10"), PromotionTypeEnum.COUPON, "coupon");
        assertThat(sku.getPriceDetailDTO().getDiscountPriceDetail()).isEmpty();
        assertThat(sku.getPriceDetailDTO().getCouponPrice()).isZero();
    }

    /**
     * 构造已勾选商品和可选单品立减来源，不涉及数据库。
     *
     * @param id SKU ID
     * @param goodsPrice 商品金额，单位元
     * @param reduction 已发生立减，单位元
     * @return 分摊用商品
     */
    private CartSkuVO sku(String id, String goodsPrice, String reduction) {
        GoodsSku goods = new GoodsSku();
        goods.setId(id);
        goods.setGoodsId("goods-" + id);
        goods.setPrice(new BigDecimal(goodsPrice));
        CartSkuVO sku = new CartSkuVO(goods);
        sku.setChecked(true);
        sku.setNum(1);
        sku.getPriceDetailDTO().setGoodsPrice(new BigDecimal(goodsPrice));
        if (new BigDecimal(reduction).signum() > 0) {
            sku.getPriceDetailDTO().setDiscountPrice(new BigDecimal(reduction));
            sku.getPriceDetailDTO().addDiscountPriceItem(DiscountPriceItem.builder()
                    .promotionTypeEnum(PromotionTypeEnum.SINGLE_REDUCTION).discountPrice(new BigDecimal(reduction)).build());
        }
        return sku;
    }

    /**
     * 构造保持传入商品顺序的交易上下文。
     *
     * @param skus 参与商品
     * @return 交易上下文
     */
    private TradeDTO trade(CartSkuVO... skus) {
        TradeDTO trade = new TradeDTO();
        trade.setSkuList(List.of(skus));
        return trade;
    }

    /**
     * 读取无既有优惠商品的本次优惠快照。
     *
     * @param sku 当前商品
     * @return 本次优惠，单位元
     */
    private BigDecimal amount(CartSkuVO sku) {
        return sku.getPriceDetailDTO().getDiscountPriceDetail().get(0).getDiscountPrice();
    }

    /**
     * 汇总平台券和店铺券快照，排除原有单品立减。
     *
     * @param sku 当前商品
     * @return 现金券抵扣合计，单位元
     */
    private BigDecimal couponAmount(CartSkuVO sku) {
        return sku.getPriceDetailDTO().getDiscountPriceDetail().stream()
                .filter(item -> item.getPromotionTypeEnum() == PromotionTypeEnum.COUPON
                        || item.getPromotionTypeEnum() == PromotionTypeEnum.PLATFORM_COUPON)
                .map(DiscountPriceItem::getDiscountPrice).reduce(BigDecimal.ZERO, BigDecimal::add);
    }
}
