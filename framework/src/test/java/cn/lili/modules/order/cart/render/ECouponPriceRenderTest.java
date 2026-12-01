package cn.lili.modules.order.cart.render;

import java.math.BigDecimal;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.cart.render.impl.CartPriceRender;
import cn.lili.modules.order.cart.render.impl.SkuPromotionRender;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * E_COUPON 专用渲染链须回填 basePrice，避免 flowPrice=0。
 *
 * @author Mike
 * @date 2026-07-31
 */
class ECouponPriceRenderTest {

    private SkuPromotionRender skuPromotionRender;
    private CartPriceRender cartPriceRender;

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        skuPromotionRender = new SkuPromotionRender(null, null, null, null, null, null);
        cartPriceRender = new CartPriceRender();
    }

    /**
     * 验证卡密交易经过价格渲染后生成正实付金额。
     */
    @Test
    void eCouponTradeRenderStepsProducePositiveFlowPrice() {
        TradeDTO tradeDTO = buildECouponTrade(2, 158.0);

        skuPromotionRender.render(tradeDTO);
        cartPriceRender.render(tradeDTO);

        assertThat(tradeDTO.getPriceDetailDTO().getFlowPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(316.0));
        assertThat(tradeDTO.getCheckedSkuList().get(0).getPriceDetailDTO().getGoodsPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(316.0));
    }

    /**
     * 构造卡密交易测试数据。
     *
     * @param num       增量或数量
     * @param unitPrice 商品单价
     * @return 卡密交易测试数据
     */
    private TradeDTO buildECouponTrade(int num, double unitPrice) {
        GoodsSku goodsSku = new GoodsSku();
        goodsSku.setId("sku-ecoupon");
        goodsSku.setGoodsType(GoodsTypeEnum.E_COUPON.name());
        goodsSku.setPrice(BigDecimal.valueOf(unitPrice));
        goodsSku.setStoreId("store-1");

        CartSkuVO cartSkuVO = new CartSkuVO(goodsSku);
        cartSkuVO.setNum(num);
        cartSkuVO.setSubTotal(BigDecimal.valueOf(unitPrice * num));
        cartSkuVO.setCartType(CartTypeEnum.BUY_NOW);
        cartSkuVO.setChecked(true);

        CartVO cartVO = new CartVO(cartSkuVO);
        cartVO.setSkuList(List.of(cartSkuVO));

        TradeDTO tradeDTO = new TradeDTO(CartTypeEnum.BUY_NOW);
        tradeDTO.setSkuList(List.of(cartSkuVO));
        tradeDTO.setCartList(List.of(cartVO));
        return tradeDTO;
    }
}
