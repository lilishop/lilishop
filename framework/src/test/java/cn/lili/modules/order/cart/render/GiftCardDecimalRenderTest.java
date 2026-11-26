package cn.lili.modules.order.cart.render;

import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.render.impl.GiftCardRender;
import cn.lili.modules.promotion.entity.dto.GiftCardCashDeductPreviewDTO;
import cn.lili.modules.promotion.entity.vos.GiftCardCashDeductPreviewVO;
import cn.lili.modules.promotion.service.GiftCardCashService;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 礼品卡真实渲染的十进制分摊、末项尾差、重复渲染及取消抵扣测试。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class GiftCardDecimalRenderTest {

    /**
     * 小额分摊末项承接一分尾差，重复渲染先恢复净额再试算，取消选择后清空各级抵扣。
     */
    @Test
    void retainsCentsAcrossRepeatedRenderAndCancellation() {
        CartSkuVO first = sku("first", 0.01);
        CartSkuVO second = sku("second", 0.02);
        TradeDTO trade = new TradeDTO();
        trade.setMemberId("member");
        trade.setSkuList(List.of(first, second));
        trade.getPriceDetailDTO().setGoodsPrice(java.math.BigDecimal.valueOf(0.03D));
        trade.setSelectedGiftCardIds(new ArrayList<>(List.of("card")));
        GiftCardCashDeductPreviewVO preview = new GiftCardCashDeductPreviewVO();
        preview.setGiftCardDeductAmount(new BigDecimal("0.01"));
        preview.setCashPayAmount(new BigDecimal("0.02"));
        GiftCardCashService service = mock(GiftCardCashService.class);
        when(service.listAvailableMemberCards("member")).thenReturn(List.of());
        when(service.previewMemberCardDeduction(eq("member"), any())).thenReturn(preview);
        GiftCardRender render = new GiftCardRender();
        ReflectionTestUtils.setField(render, "giftCardCashService", service);

        render.render(trade);
        render.render(trade);

        assertThat(first.getPriceDetailDTO().getGiftCardPrice()).isZero();
        assertThat(second.getPriceDetailDTO().getGiftCardPrice()).isEqualByComparingTo("0.01");
        assertThat(trade.getPriceDetailDTO().getGiftCardPrice()).isEqualByComparingTo("0.01");
        assertThat(first.getPriceDetailDTO().getFlowPrice()
                .add(second.getPriceDetailDTO().getFlowPrice())).isEqualByComparingTo("0.02");
        ArgumentCaptor<GiftCardCashDeductPreviewDTO> requests = ArgumentCaptor.forClass(GiftCardCashDeductPreviewDTO.class);
        verify(service, times(2)).previewMemberCardDeduction(eq("member"), requests.capture());
        assertThat(requests.getAllValues()).allSatisfy(request -> assertThat(request.getOrderAmount()).isEqualByComparingTo("0.03"));

        trade.setSelectedGiftCardIds(List.of());
        render.render(trade);

        assertThat(first.getPriceDetailDTO().getGiftCardPrice()).isZero();
        assertThat(second.getPriceDetailDTO().getGiftCardPrice()).isZero();
        assertThat(trade.getPriceDetailDTO().getGiftCardPrice()).isZero();
        assertThat(trade.getGiftCardDeductTotal()).isZero();
        assertThat(first.getPriceDetailDTO().getFlowPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(0.01D));
        assertThat(second.getPriceDetailDTO().getFlowPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(0.02D));
        verify(service, times(2)).previewMemberCardDeduction(eq("member"), any());
    }

    /**
     * 构造金额已就绪的已勾选商品。
     *
     * @param id SKU ID
     * @param amount 商品金额，单位元
     * @return 礼品卡分摊商品
     */
    private CartSkuVO sku(String id, double amount) {
        GoodsSku goods = new GoodsSku();
        goods.setId(id);
        goods.setPrice(BigDecimal.valueOf(amount));
        CartSkuVO sku = new CartSkuVO(goods);
        sku.setChecked(true);
        sku.setNum(1);
        sku.getPriceDetailDTO().setGoodsPrice(java.math.BigDecimal.valueOf(amount));
        return sku;
    }
}
