package cn.lili.modules.order.cart.render.impl;

import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.goods.entity.dos.Category;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.CategoryService;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.promotion.entity.dos.PointsGoods;
import cn.lili.modules.store.entity.enums.StoreCommissionModeEnum;
import cn.lili.modules.store.entity.vos.StoreDetailVO;
import cn.lili.modules.store.service.StoreDetailService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * 平台交易佣金渲染器单元测试，验证按店铺统一比例与按商品分类两种抽佣模式的兼容行为。
 *
 * @author Bulbasaur
 * @since 2026-12-14
 */
@ExtendWith(MockitoExtension.class)
class CommissionRenderStoreModeTest {

    @Mock
    private CategoryService categoryService;
    @Mock
    private StoreDetailService storeDetailService;

    private CommissionRender commissionRender;

    /**
     * 初始化被测渲染器。
     */
    @BeforeEach
    void setUp() {
        commissionRender = new CommissionRender(categoryService, storeDetailService);
    }

    /**
     * 店铺启用 STORE 模式时，应覆盖商品分类佣金且跳过分类查询，同时记录 STORE 来源快照。
     */
    @Test
    void storeModeOverridesCategoryCommissionAndSkipsCategoryLookup() {
        StoreDetailVO storeDetail = new StoreDetailVO();
        storeDetail.setStoreId("store-1");
        storeDetail.setCommissionMode(StoreCommissionModeEnum.STORE.name());
        storeDetail.setCommissionRate(new BigDecimal("5.50"));
        when(storeDetailService.getStoreDetailVO("store-1")).thenReturn(storeDetail);

        TradeDTO tradeDTO = buildTrade("store-1", "100,200,300", new BigDecimal("200.00"), CartTypeEnum.CART);

        commissionRender.render(tradeDTO);

        PriceDetailDTO detail = tradeDTO.getCartList().get(0).getCheckedSkuList().get(0).getPriceDetailDTO();
        assertThat(detail.getPlatFormCommissionMode()).isEqualTo("STORE");
        assertThat(detail.getPlatFormCommissionPoint()).isEqualTo(5.5D);
        assertThat(detail.getPlatFormCommission()).isEqualByComparingTo("11.00");
        assertThat(detail.getBillPrice()).isEqualByComparingTo("189.00");
        verifyNoInteractions(categoryService);
    }

    /**
     * 店铺启用 STORE 模式并配置 0% 免佣金时，应将平台佣金清零并全额结算给商家。
     */
    @Test
    void storeModeZeroRateClearsCommission() {
        StoreDetailVO storeDetail = new StoreDetailVO();
        storeDetail.setStoreId("store-zero");
        storeDetail.setCommissionMode(StoreCommissionModeEnum.STORE.name());
        storeDetail.setCommissionRate(BigDecimal.ZERO);
        when(storeDetailService.getStoreDetailVO("store-zero")).thenReturn(storeDetail);

        TradeDTO tradeDTO = buildTrade("store-zero", "100,200,300", new BigDecimal("100.00"), CartTypeEnum.CART);
        // 预设非零旧佣金，验证置为 0% 时能够彻底清零
        tradeDTO.getCartList().get(0).getCheckedSkuList().get(0).getPriceDetailDTO().setPlatFormCommissionPoint(10D);

        commissionRender.render(tradeDTO);

        PriceDetailDTO detail = tradeDTO.getCartList().get(0).getCheckedSkuList().get(0).getPriceDetailDTO();
        assertThat(detail.getPlatFormCommissionMode()).isEqualTo("STORE");
        assertThat(detail.getPlatFormCommissionPoint()).isEqualTo(0D);
        assertThat(detail.getPlatFormCommission()).isEqualByComparingTo("0.00");
        assertThat(detail.getBillPrice()).isEqualByComparingTo("100.00");
        verifyNoInteractions(categoryService);
    }

    /**
     * 店铺为 CATEGORY 模式或历史空模式时，应沿用末级商品分类佣金比例并写入 CATEGORY 快照。
     */
    @Test
    void categoryModeOrNullFallsBackToLeafCategoryRate() {
        StoreDetailVO storeDetail = new StoreDetailVO();
        storeDetail.setStoreId("store-cat");
        storeDetail.setCommissionMode(null);
        when(storeDetailService.getStoreDetailVO("store-cat")).thenReturn(storeDetail);

        Category leaf = new Category();
        leaf.setId("300");
        leaf.setCommissionRate(12D);
        when(categoryService.getCategoryById("300")).thenReturn(leaf);

        TradeDTO tradeDTO = buildTrade("store-cat", "100,200,300", new BigDecimal("100.00"), CartTypeEnum.CART);

        commissionRender.render(tradeDTO);

        PriceDetailDTO detail = tradeDTO.getCartList().get(0).getCheckedSkuList().get(0).getPriceDetailDTO();
        assertThat(detail.getPlatFormCommissionMode()).isEqualTo("CATEGORY");
        assertThat(detail.getPlatFormCommissionPoint()).isEqualTo(12D);
        assertThat(detail.getPlatFormCommission()).isEqualByComparingTo("12.00");
        assertThat(detail.getBillPrice()).isEqualByComparingTo("88.00");
        verify(categoryService).getCategoryById("300");
    }

    /**
     * 积分兑换订单在 STORE 模式下仍应遵循积分活动约定结算价，不被普通佣金覆盖。
     */
    @Test
    void pointsOrderKeepsSettlementPriceUnderStoreCommissionMode() {
        StoreDetailVO storeDetail = new StoreDetailVO();
        storeDetail.setStoreId("store-points");
        storeDetail.setCommissionMode(StoreCommissionModeEnum.STORE.name());
        storeDetail.setCommissionRate(new BigDecimal("8.00"));
        when(storeDetailService.getStoreDetailVO("store-points")).thenReturn(storeDetail);

        TradeDTO tradeDTO = buildTrade("store-points", "100,200,300", BigDecimal.ZERO, CartTypeEnum.POINTS);
        PointsGoods pointsGoods = new PointsGoods();
        pointsGoods.setSettlementPrice(new BigDecimal("45.00"));
        CartSkuVO skuVO = tradeDTO.getCartList().get(0).getCheckedSkuList().get(0);
        skuVO.setPromotionMap(Map.of(PromotionTypeEnum.POINTS_GOODS.name() + "-1", pointsGoods));
        tradeDTO.setSkuList(List.of(skuVO));

        commissionRender.render(tradeDTO);

        PriceDetailDTO detail = skuVO.getPriceDetailDTO();
        assertThat(detail.getPlatFormCommissionMode()).isEqualTo("STORE");
        assertThat(detail.getSettlementPrice()).isEqualByComparingTo("45.00");
        assertThat(detail.getBillPrice()).isEqualByComparingTo("45.00");
    }

    /**
     * 构造包含单个店铺与单个勾选商品的交易测试上下文。
     *
     * @param storeId      店铺 ID
     * @param categoryPath 商品分类路径
     * @param goodsPrice   商品总金额，单位元
     * @param cartType     购物车业务类型
     * @return 交易传输对象
     */
    private TradeDTO buildTrade(String storeId, String categoryPath, BigDecimal goodsPrice, CartTypeEnum cartType) {
        GoodsSku goodsSku = new GoodsSku();
        goodsSku.setStoreId(storeId);
        goodsSku.setCategoryPath(categoryPath);

        CartSkuVO skuVO = new CartSkuVO(goodsSku);
        skuVO.setChecked(true);
        PriceDetailDTO price = new PriceDetailDTO();
        price.setOriginalPrice(goodsPrice);
        price.setGoodsPrice(goodsPrice);
        skuVO.setPriceDetailDTO(price);

        CartVO cartVO = new CartVO(skuVO);
        cartVO.setStoreId(storeId);
        cartVO.setSkuList(List.of(skuVO));

        TradeDTO tradeDTO = new TradeDTO(cartType);
        tradeDTO.setCartList(List.of(cartVO));
        tradeDTO.setSkuList(List.of(skuVO));
        return tradeDTO;
    }
}
