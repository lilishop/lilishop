package cn.lili.modules.order.cart.support;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.order.cart.entity.dto.MemberCouponDTO;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.service.MemberCouponService;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import cn.lili.modules.search.service.GoodsSearchService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;

import java.math.BigDecimal;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;

/**
 * 购物车优惠券支持类单元测试，验证优惠券选中/取消、适用范围过滤、消费门槛校验及可用券数量统计。
 *
 * @author Bulbasaur
 * @since 2026-11-13
 */
class CartCouponSupportTest {

    private MemberCouponService memberCouponService;
    private GoodsSearchService goodsSearchService;
    private GoodsSkuService goodsSkuService;
    private CartCouponSupport couponSupport;

    @BeforeEach
    void setUp() {
        memberCouponService = mock(MemberCouponService.class);
        goodsSearchService = mock(GoodsSearchService.class);
        goodsSkuService = mock(GoodsSkuService.class);
        couponSupport = new CartCouponSupport(memberCouponService, goodsSearchService, goodsSkuService);
    }

    /**
     * 验证使用不存在或已过期的优惠券时抛出 COUPON_EXPIRED 异常。
     */
    @Test
    @DisplayName("优惠券不存在或已过期时抛出COUPON_EXPIRED")
    void shouldThrowWhenCouponNotFound() {
        TradeDTO tradeDTO = new TradeDTO(CartTypeEnum.CART);
        when(memberCouponService.getMemberCoupon(any())).thenReturn(null);

        assertThatThrownBy(() -> couponSupport.selectCoupon(tradeDTO, "M1", "C1", true, CartTypeEnum.CART))
                .isInstanceOf(ServiceException.class)
                .extracting(e -> ((ServiceException) e).getResultCode())
                .isEqualTo(ResultCode.COUPON_EXPIRED);
    }

    /**
     * 验证满足消费门槛的平台券可以被成功应用，且支持取消使用。
     */
    @Test
    @DisplayName("满足门槛的平台券正常应用并在取消时清除")
    void shouldApplyAndCancelPlatformCoupon() {
        TradeDTO tradeDTO = buildTradeWithSku("SKU-1", "STORE-1", 100.0, 2);
        GoodsSku sku = tradeDTO.getSkuList().get(0).getGoodsSku();
        when(goodsSkuService.getGoodsSkuByIdFromCache("SKU-1")).thenReturn(sku);

        MemberCoupon platformCoupon = new MemberCoupon();
        platformCoupon.setId("C-PLAT");
        platformCoupon.setPlatformFlag(true);
        platformCoupon.setScopeType(PromotionsScopeTypeEnum.ALL.name());
        platformCoupon.setConsumeThreshold(new BigDecimal("150.0"));
        when(memberCouponService.getMemberCoupon(any())).thenReturn(platformCoupon);

        couponSupport.selectCoupon(tradeDTO, "M1", "C-PLAT", true, CartTypeEnum.CART);
        assertThat(tradeDTO.getPlatformCoupon()).isNotNull();
        assertThat(tradeDTO.getPlatformCoupon().getMemberCoupon().getId()).isEqualTo("C-PLAT");
        assertThat(tradeDTO.getPlatformCoupon().getSkuDetail().get("SKU-1")).isEqualByComparingTo("200.00");

        couponSupport.selectCoupon(tradeDTO, "M1", "C-PLAT", false, CartTypeEnum.CART);
        assertThat(tradeDTO.getPlatformCoupon()).isNull();
    }

    /**
     * 验证商品金额未达消费门槛时不会应用店铺优惠券。
     */
    @Test
    @DisplayName("未达到消费门槛时不应用店铺优惠券")
    void shouldNotApplyStoreCouponWhenBelowThreshold() {
        TradeDTO tradeDTO = buildTradeWithSku("SKU-1", "STORE-1", 50.0, 1);
        GoodsSku sku = tradeDTO.getSkuList().get(0).getGoodsSku();
        when(goodsSkuService.getGoodsSkuByIdFromCache("SKU-1")).thenReturn(sku);

        MemberCoupon storeCoupon = new MemberCoupon();
        storeCoupon.setId("C-STORE");
        storeCoupon.setPlatformFlag(false);
        storeCoupon.setStoreId("STORE-1");
        storeCoupon.setScopeType(PromotionsScopeTypeEnum.ALL.name());
        storeCoupon.setConsumeThreshold(new BigDecimal("100.0"));
        when(memberCouponService.getMemberCoupon(any())).thenReturn(storeCoupon);

        couponSupport.selectCoupon(tradeDTO, "M1", "C-STORE", true, CartTypeEnum.CART);
        assertThat(tradeDTO.getStoreCoupons()).doesNotContainKey("STORE-1");
    }

    /**
     * 验证取消店铺优惠券时仅移除对应店铺的券。
     */
    @Test
    @DisplayName("取消店铺优惠券时移除指定店铺槽位")
    void shouldRemoveStoreCouponWhenUseFalse() {
        TradeDTO tradeDTO = buildTradeWithSku("SKU-1", "STORE-1", 100.0, 1);
        MemberCoupon storeCoupon = new MemberCoupon();
        storeCoupon.setId("C-STORE");
        storeCoupon.setPlatformFlag(false);
        storeCoupon.setStoreId("STORE-1");
        tradeDTO.getStoreCoupons().put("STORE-1", new MemberCouponDTO(new HashMap<>(), storeCoupon));
        when(memberCouponService.getMemberCoupon(any())).thenReturn(storeCoupon);

        couponSupport.selectCoupon(tradeDTO, "M1", "C-STORE", false, CartTypeEnum.CART);
        assertThat(tradeDTO.getStoreCoupons()).isEmpty();
    }

    /**
     * 验证可用优惠券数量统计整合单品券与全品类门槛券。
     */
    @Test
    @DisplayName("统计可用优惠券数量包含单品券与满足门槛的全品类券")
    void shouldCountAvailableCouponsCorrectly() {
        TradeDTO tradeDTO = buildTradeWithSku("SKU-1", "STORE-1", 100.0, 2);
        tradeDTO.setMemberId("M1");

        GoodsIndex goodsIndex = mock(GoodsIndex.class);
        when(goodsIndex.getPromotionMap()).thenReturn(Map.of("COUPON-C1", new Object()));
        when(goodsSearchService.getGoodsBySkuIds(eq(List.of("SKU-1")), isNull()))
                .thenReturn(List.of(goodsIndex));
        when(memberCouponService.getCurrentGoodsCanUse(eq("M1"), eq(List.of("C1")), argThat(
                amount -> amount != null && amount.compareTo(new BigDecimal("200")) == 0)))
                .thenReturn(List.of(new MemberCoupon()));

        MemberCoupon matchedAllScope = new MemberCoupon();
        matchedAllScope.setConsumeThreshold(new BigDecimal("100.0"));
        MemberCoupon unmatchedAllScope = new MemberCoupon();
        unmatchedAllScope.setConsumeThreshold(new BigDecimal("300.0"));
        when(memberCouponService.getAllScopeMemberCoupon(eq("M1"), eq(List.of("STORE-1"))))
                .thenReturn(List.of(matchedAllScope, unmatchedAllScope));

        Long count = couponSupport.getCanUseCoupon(tradeDTO);
        assertThat(count).isEqualTo(2L);
    }

    /**
     * 验证0.29或0.57元乘100件恰达门槛时，统计和选券均不被浮点尾差误判。
     *
     * @param unitPrice 商品单价，单位元
     */
    @ParameterizedTest
    @ValueSource(doubles = {0.29, 0.57})
    void shouldCompareCouponThresholdWithDecimalProduct(double unitPrice) {
        TradeDTO trade = buildTradeWithSku("SKU-1", "STORE-1", unitPrice, 100);
        trade.setMemberId("M1");
        BigDecimal expected = BigDecimal.valueOf(unitPrice).multiply(new BigDecimal("100"));
        MemberCoupon coupon = new MemberCoupon();
        coupon.setId("C1");
        coupon.setPlatformFlag(false);
        coupon.setStoreId("STORE-1");
        coupon.setScopeType(PromotionsScopeTypeEnum.ALL.name());
        coupon.setConsumeThreshold(expected);
        when(goodsSearchService.getGoodsBySkuIds(anyList(), isNull())).thenReturn(List.of());
        when(memberCouponService.getAllScopeMemberCoupon("M1", List.of("STORE-1"))).thenReturn(List.of(coupon));
        when(memberCouponService.getMemberCoupon(any())).thenReturn(coupon);
        when(goodsSkuService.getGoodsSkuByIdFromCache("SKU-1")).thenReturn(trade.getSkuList().get(0).getGoodsSku());

        assertThat(couponSupport.getCanUseCoupon(trade)).isEqualTo(1L);
        couponSupport.selectCoupon(trade, "M1", "C1", true, CartTypeEnum.CART);
        assertThat(trade.getStoreCoupons()).containsKey("STORE-1");

        coupon.setConsumeThreshold(expected.add(new BigDecimal("0.01")));
        TradeDTO belowThreshold = buildTradeWithSku("SKU-1", "STORE-1", unitPrice, 100);
        belowThreshold.setMemberId("M1");
        assertThat(couponSupport.getCanUseCoupon(belowThreshold)).isZero();
        couponSupport.selectCoupon(belowThreshold, "M1", "C1", true, CartTypeEnum.CART);
        assertThat(belowThreshold.getStoreCoupons()).isEmpty();
    }

    /**
     * 指定商品券查询的金额参数保持十进制，不能在数据库门槛比较前退回Double。
     */
    @Test
    void shouldPassExactDecimalSumToCouponQuery() {
        TradeDTO trade = buildTradeWithSku("SKU-1", "STORE-1", 0.29, 100);
        trade.setMemberId("M1");
        TradeDTO other = buildTradeWithSku("SKU-2", "STORE-1", 0.57, 100);
        trade.getSkuList().addAll(other.getSkuList());
        GoodsIndex index = mock(GoodsIndex.class);
        when(index.getPromotionMap()).thenReturn(Map.of("COUPON-C1", new Object()));
        when(goodsSearchService.getGoodsBySkuIds(anyList(), isNull())).thenReturn(List.of(index));
        when(memberCouponService.getCurrentGoodsCanUse(anyString(), anyList(), any(BigDecimal.class))).thenReturn(List.of());

        couponSupport.getCanUseCoupon(trade);

        ArgumentCaptor<BigDecimal> amount = ArgumentCaptor.forClass(BigDecimal.class);
        verify(memberCouponService).getCurrentGoodsCanUse(eq("M1"), eq(List.of("C1")), amount.capture());
        assertThat(amount.getValue()).isEqualByComparingTo("86.00");
    }

    /**
     * 验证迁移金额计算后仍保留未勾选商品计入统计总额的旧范围，范围调整另行处理。
     */
    @Test
    void shouldPreserveLegacyCountScope() {
        TradeDTO trade = buildTradeWithSku("SKU-1", "STORE-1", 0.29, 100);
        trade.setMemberId("M1");
        TradeDTO unchecked = buildTradeWithSku("SKU-2", "STORE-1", 1, 1);
        unchecked.getSkuList().get(0).setChecked(false);
        trade.getSkuList().addAll(unchecked.getSkuList());
        MemberCoupon coupon = new MemberCoupon();
        coupon.setConsumeThreshold(new BigDecimal("30"));
        when(goodsSearchService.getGoodsBySkuIds(anyList(), isNull())).thenReturn(List.of());
        when(memberCouponService.getAllScopeMemberCoupon("M1", List.of("STORE-1"))).thenReturn(List.of(coupon));

        assertThat(couponSupport.getCanUseCoupon(trade)).isEqualTo(1L);
    }

    /**
     * 空购物车不计算金额，不访问优惠券或商品服务。
     */
    @Test
    void shouldReturnZeroForEmptyOrMissingSkuList() {
        TradeDTO trade = new TradeDTO(CartTypeEnum.CART);
        assertThat(couponSupport.getCanUseCoupon(trade)).isZero();
        trade.setSkuList(null);
        assertThat(couponSupport.getCanUseCoupon(trade)).isZero();
        verifyNoInteractions(memberCouponService, goodsSearchService, goodsSkuService);
    }

    /**
     * 构造具有服务端单价和选中状态的单SKU购物车。
     *
     * @param skuId SKU ID
     * @param storeId 店铺ID
     * @param price 单价，单位元
     * @param num 件数
     * @return 待校验优惠券的购物车
     */
    private TradeDTO buildTradeWithSku(String skuId, String storeId, double price, int num) {
        TradeDTO tradeDTO = new TradeDTO(CartTypeEnum.CART);
        GoodsSku sku = new GoodsSku();
        sku.setId(skuId);
        sku.setStoreId(storeId);
        sku.setPrice(BigDecimal.valueOf(price));
        sku.setCategoryPath("1,2");
        sku.setStoreCategoryPath("10");

        CartSkuVO cartSkuVO = new CartSkuVO(sku, Collections.emptyMap());
        cartSkuVO.setStoreId(storeId);
        cartSkuVO.setPurchasePrice(BigDecimal.valueOf(price));
        cartSkuVO.setNum(num);
        cartSkuVO.setChecked(true);
        tradeDTO.getSkuList().add(cartSkuVO);
        return tradeDTO;
    }
}
