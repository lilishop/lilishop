package cn.lili.modules.promotion.entity;

import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.cart.entity.vo.FullDiscountVO;
import cn.lili.modules.order.cart.render.impl.FullDiscountRender;
import cn.lili.modules.promotion.entity.dos.FullDiscount;
import cn.lili.modules.promotion.entity.dto.FullDiscountGiftItem;
import cn.lili.modules.promotion.entity.dto.FullDiscountRuleDTO;
import cn.lili.modules.promotion.entity.enums.FullDiscountTypeEnum;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 满优惠（FullDiscount）十进制高精度金额与阶梯算价测试
 * 验证满减、满折、阶梯命中及赠品原价等字段向 BigDecimal 迁移后的计算精度。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class FullDiscountDecimalTest {

    @Test
    @DisplayName("满减三级阶梯命中最高档并按BigDecimal高精度分摊验证")
    void testFullMinusMultiTierAllocation() {
        FullDiscountVO activity = new FullDiscountVO();
        activity.setId("ACT_MINUS");
        activity.setPromotionName("阶梯满减大促");
        activity.setActivityType(FullDiscountTypeEnum.FULL_MINUS.name());
        activity.setFullMinusFlag(true);

        List<FullDiscountRuleDTO> rules = new ArrayList<>();
        rules.add(FullDiscountRuleDTO.builder().fullMoney(new BigDecimal("100.00")).fullMinus(new BigDecimal("10.00")).build());
        rules.add(FullDiscountRuleDTO.builder().fullMoney(new BigDecimal("200.00")).fullMinus(new BigDecimal("25.00")).build());
        rules.add(FullDiscountRuleDTO.builder().fullMoney(new BigDecimal("300.00")).fullMinus(new BigDecimal("50.00")).build());
        activity.setRuleList(rules);

        // 构造2个SKU，总计 350.00 元，应命中 300 减 50 档
        CartSkuVO sku1 = buildSku("SKU1", new BigDecimal("150.00"), 1, activity);
        CartSkuVO sku2 = buildSku("SKU2", new BigDecimal("200.00"), 1, activity);

        CartVO cart = new CartVO();
        cart.setStoreId("STORE_1");
        cart.setSkuList(List.of(sku1, sku2));

        TradeDTO trade = new TradeDTO(CartTypeEnum.CART);
        trade.setCartList(List.of(cart));
        trade.setSkuList(List.of(sku1, sku2));

        FullDiscountRender render = new FullDiscountRender(null);
        render.render(trade);

        // sku1 价格 150，sku2 价格 200，总计 350，分摊 50 元：
        // sku1 分摊: 50 * (150/350) = 21.43
        // sku2 分摊: 50 - 21.43 = 28.57
        BigDecimal discount1 = sku1.getPriceDetailDTO().getDiscountPrice();
        BigDecimal discount2 = sku2.getPriceDetailDTO().getDiscountPrice();

        assertThat(discount1.add(discount2)).isEqualByComparingTo(new BigDecimal("50.00"));
        assertThat(sku1.getPriceDetailDTO().getFlowPrice().add(sku2.getPriceDetailDTO().getFlowPrice()))
                .isEqualByComparingTo(new BigDecimal("300.00"));
    }

    @Test
    @DisplayName("满件减钱（FULL_COUNT_MINUS）门槛与十进制金额分摊验证")
    void testFullCountMinusDecimalAllocation() {
        FullDiscountVO activity = new FullDiscountVO();
        activity.setId("ACT_COUNT");
        activity.setPromotionName("2件立减15元");
        activity.setActivityType(FullDiscountTypeEnum.FULL_COUNT_MINUS.name());
        activity.setFullMinusFlag(true);

        List<FullDiscountRuleDTO> rules = new ArrayList<>();
        rules.add(FullDiscountRuleDTO.builder().fullNum(2D).fullMinus(new BigDecimal("15.00")).build());
        activity.setRuleList(rules);

        CartSkuVO sku1 = buildSku("SKU_A", new BigDecimal("60.00"), 1, activity);
        CartSkuVO sku2 = buildSku("SKU_B", new BigDecimal("40.00"), 1, activity);

        CartVO cart = new CartVO();
        cart.setStoreId("STORE_1");
        cart.setSkuList(List.of(sku1, sku2));

        TradeDTO trade = new TradeDTO(CartTypeEnum.CART);
        trade.setCartList(List.of(cart));
        trade.setSkuList(List.of(sku1, sku2));

        FullDiscountRender render = new FullDiscountRender(null);
        render.render(trade);

        // 2件减15，总价 100，减后流水 85
        BigDecimal discountSum = sku1.getPriceDetailDTO().getDiscountPrice().add(sku2.getPriceDetailDTO().getDiscountPrice());
        assertThat(discountSum).isEqualByComparingTo(new BigDecimal("15.00"));
        BigDecimal flowSum = sku1.getPriceDetailDTO().getFlowPrice().add(sku2.getPriceDetailDTO().getFlowPrice());
        assertThat(flowSum).isEqualByComparingTo(new BigDecimal("85.00"));
    }

    @Test
    @DisplayName("阶梯赠品原价与元数据高精度保持验证")
    void testFullGiftItemPrice() {
        FullDiscountGiftItem giftItem = FullDiscountGiftItem.builder()
                .skuId("GIFT_SKU_1")
                .goodsName("赠品高档杯")
                .price(new BigDecimal("88.88"))
                .num(2)
                .build();

        assertThat(giftItem.getPrice()).isEqualByComparingTo(new BigDecimal("88.88"));
        assertThat(giftItem.validNum()).isEqualTo(2);
    }

    @Test
    @DisplayName("FullDiscountVO notice格式化去除多余零")
    void testFullDiscountVONotice() {
        FullDiscountVO activity = new FullDiscountVO();
        activity.setActivityType(FullDiscountTypeEnum.FULL_MINUS.name());
        activity.setFullMoney(new BigDecimal("100.00"));
        activity.setFullMinus(new BigDecimal("20.00"));
        activity.setFullMinusFlag(true);

        List<FullDiscountRuleDTO> rules = new ArrayList<>();
        rules.add(FullDiscountRuleDTO.builder().fullMoney(new BigDecimal("100.00")).fullMinus(new BigDecimal("20.00")).build());
        activity.setRuleList(rules);

        String notice = activity.notice();
        assertThat(notice).contains("满100元减20元");
    }

    private CartSkuVO buildSku(String skuId, BigDecimal unitPrice, int num, FullDiscount activity) {
        GoodsSku goodsSku = new GoodsSku();
        goodsSku.setId(skuId);
        goodsSku.setGoodsName("测试商品-" + skuId);
        goodsSku.setPrice(unitPrice);

        CartSkuVO cartSkuVO = new CartSkuVO(goodsSku);
        cartSkuVO.setNum(num);
        cartSkuVO.setChecked(true);
        cartSkuVO.setPurchasePrice(unitPrice);
        cartSkuVO.setSubTotal(unitPrice.multiply(BigDecimal.valueOf(num)));
        cartSkuVO.setStoreId("STORE_1");
        cartSkuVO.getPriceDetailDTO().setGoodsPrice(cartSkuVO.getSubTotal());
        cartSkuVO.getPriceDetailDTO().setOriginalPrice(cartSkuVO.getSubTotal());
        cartSkuVO.getPriceDetailDTO().setFlowPrice(cartSkuVO.getSubTotal());

        Map<String, Object> promoMap = new HashMap<>();
        promoMap.put(PromotionTypeEnum.FULL_DISCOUNT.name() + "-" + activity.getId(), activity);
        cartSkuVO.setPromotionMap(promoMap);

        return cartSkuVO;
    }
}
