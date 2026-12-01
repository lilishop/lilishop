package cn.lili.modules.order.cart.render;

import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.cart.entity.vo.FullDiscountVO;
import cn.lili.modules.order.cart.render.impl.FullDiscountRender;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.promotion.entity.dto.FullDiscountRuleDTO;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.util.Date;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 满折真实渲染至订单优惠快照的十进制金额及历史舍入口径回归测试。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class PromotionPriceDecimalRenderTest {

    /**
     * 验证小额商品、批量购买及多位折数仍按原顺序落位，十进制快照与实付一致。
     * 8.55折的旧口径先将8.55/10落位为0.86，迁移金额类型时不得悄悄改成0.855。
     *
     * @param unit 单价，单位元
     * @param quantity 购买件数
     * @param rate 折数，8.5表示八五折
     * @param discount 成交优惠，单位元
     * @param flow 成交实付，单位元
     */
    @ParameterizedTest
    @CsvSource({"0.29,100,8.5,4.35,24.65", "0.57,100,8.5,8.55,48.45",
            "0.05,1,9,0.01,0.04", "1,1,8.55,0.14,0.86"})
    void preservesFullRateRoundingThroughOrderSnapshot(String unit, int quantity, double rate,
                                                       String discount, String flow) {
        FullDiscountRuleDTO rule = new FullDiscountRuleDTO();
        rule.setFullMoney(new BigDecimal("0.01"));
        rule.setFullRate(rate);
        FullDiscountVO activity = new FullDiscountVO();
        activity.setId("rate-activity");
        activity.setStoreId("store");
        activity.setActivityType("FULL_RATE");
        activity.setScopeType("ALL");
        activity.setStartTime(new Date(System.currentTimeMillis() - 60000));
        activity.setEndTime(new Date(System.currentTimeMillis() + 60000));
        activity.setRulesJson(JSON.toJSONString(List.of(rule)));

        GoodsSku goods = new GoodsSku();
        goods.setId("sku");
        goods.setGoodsId("goods");
        goods.setStoreId("store");
        goods.setPrice(new BigDecimal(unit));
        CartSkuVO sku = new CartSkuVO(goods);
        sku.setChecked(true);
        sku.setNum(quantity);
        sku.getPriceDetailDTO().setGoodsPrice(new BigDecimal(unit).multiply(BigDecimal.valueOf(quantity)));
        sku.setPromotionMap(Map.of(PromotionTypeEnum.FULL_DISCOUNT.name() + "-" + activity.getId(), activity));
        CartVO cart = new CartVO();
        cart.setStoreId("store");
        cart.setSkuList(List.of(sku));
        TradeDTO trade = new TradeDTO();
        trade.setCartList(List.of(cart));
        trade.setSkuList(List.of(sku));

        new FullDiscountRender(null).render(trade);

        assertThat(sku.getPriceDetailDTO().getFlowPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(Double.valueOf(flow)));
        assertThat(sku.getPriceDetailDTO().getDiscountPriceDetail()).hasSize(1);
        assertThat(sku.getPriceDetailDTO().getDiscountPriceDetail().get(0).getDiscountPrice())
                .isEqualByComparingTo(discount);
        OrderItem order = new OrderItem();
        order.setPriceDetailDTO(sku.getPriceDetailDTO());
        assertThat(order.getPriceDetailDTO().getDiscountPriceDetail().get(0).getDiscountPrice())
                .isEqualByComparingTo(discount);
    }

    /**
     * 金额恰达最高可用档时正确命中，下一档和未达首档的凑单差额均精确展示一分钱。
     */
    @Test
    void matchesExactCentThresholdAndPromptsRemainingCent() {
        FullDiscountVO activity = minusActivity("activity", null, 0.30, 0.01);
        FullDiscountRuleDTO next = new FullDiscountRuleDTO();
        next.setFullMoney(new BigDecimal("0.31"));
        next.setFullMinus(new BigDecimal("0.02"));
        activity.setRulesJson(JSON.toJSONString(List.of(JSON.parseArray(activity.getRulesJson(), FullDiscountRuleDTO.class).get(0), next)));
        CartSkuVO first = sku("first", 0.10, activity);
        CartSkuVO second = sku("second", 0.20, activity);

        CartVO cart = render(first, second);

        assertThat(cart.getIsFull()).isTrue();
        assertThat(cart.getPromotionNotice()).contains("再买0.01元");
        assertThat(first.getPriceDetailDTO().getDiscountPrice()
                .add(second.getPriceDetailDTO().getDiscountPrice())).isEqualByComparingTo("0.01");
        CartSkuVO below = sku("below", 0.29, activity);
        CartVO belowCart = render(below);
        assertThat(belowCart.getIsFull()).isFalse();
        assertThat(belowCart.getPromotionNotice()).contains("还差0.01元");
        assertThat(below.getPriceDetailDTO().getDiscountPriceDetail()).isEmpty();
    }

    /**
     * 同店不同SKU范围的活动分别计价，不能把另一个活动的金额合并用于达门槛。
     */
    @Test
    void keepsActivityAmountsIndependent() {
        CartSkuVO first = sku("first", 0.15, minusActivity("activity-a", "first", 0.20, 0.01));
        CartSkuVO second = sku("second", 0.15, minusActivity("activity-b", "second", 0.15, 0.01));

        CartVO cart = render(first, second);

        assertThat(cart.getFullDiscountList()).hasSize(2);
        assertThat(first.getPriceDetailDTO().getDiscountPrice()).isZero();
        assertThat(second.getPriceDetailDTO().getDiscountPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(0.01D));
    }

    /**
     * 构造有效的满额减免规则，覆盖原有Double规则读取边界。
     *
     * @param id 活动ID
     * @param scopeIds 适用SKU ID，null表示全品类
     * @param threshold 门槛，单位元
     * @param amount 减免金额，单位元
     * @return 满额活动
     */
    private FullDiscountVO minusActivity(String id, String scopeIds, double threshold, double amount) {
        FullDiscountRuleDTO rule = new FullDiscountRuleDTO();
        rule.setFullMoney(BigDecimal.valueOf(threshold));
        rule.setFullMinus(BigDecimal.valueOf(amount));
        FullDiscountVO activity = new FullDiscountVO();
        activity.setId(id);
        activity.setStoreId("store");
        activity.setActivityType("FULL_MINUS");
        activity.setScopeType(scopeIds == null ? "ALL" : "PORTION_GOODS");
        activity.setScopeId(scopeIds);
        activity.setStartTime(new Date(System.currentTimeMillis() - 60000));
        activity.setEndTime(new Date(System.currentTimeMillis() + 60000));
        activity.setRulesJson(JSON.toJSONString(List.of(rule)));
        return activity;
    }

    /**
     * 构造已勾选且绑定指定活动的商品。
     *
     * @param id SKU ID
     * @param amount 商品金额，单位元
     * @param activity 参与活动
     * @return 计价商品
     */
    private CartSkuVO sku(String id, double amount, FullDiscountVO activity) {
        GoodsSku goods = new GoodsSku();
        goods.setId(id);
        goods.setStoreId("store");
        goods.setPrice(BigDecimal.valueOf(amount));
        CartSkuVO sku = new CartSkuVO(goods);
        sku.setChecked(true);
        sku.setNum(1);
        sku.getPriceDetailDTO().setGoodsPrice(java.math.BigDecimal.valueOf(amount));
        sku.setPromotionMap(Map.of(PromotionTypeEnum.FULL_DISCOUNT.name() + "-" + activity.getId(), activity));
        return sku;
    }

    /**
     * 执行真实满额活动渲染。
     *
     * @param skus 店铺商品
     * @return 渲染后的店铺购物车
     */
    private CartVO render(CartSkuVO... skus) {
        CartVO cart = new CartVO();
        cart.setStoreId("store");
        cart.setSkuList(List.of(skus));
        TradeDTO trade = new TradeDTO();
        trade.setSkuList(List.of(skus));
        trade.setCartList(List.of(cart));
        new FullDiscountRender(null).render(trade);
        return cart;
    }
}
