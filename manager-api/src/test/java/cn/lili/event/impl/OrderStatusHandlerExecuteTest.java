package cn.lili.event.impl;

import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.service.TradeService;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;

/**
 * 零元交易自动支付（含促销后 E_COUPON flowPrice=0）。
 *
 * @author Mike
 * @date 2026-08-02
 */
class OrderStatusHandlerExecuteTest {

    private OrderStatusHandlerExecute handler;
    private TradeService tradeService;

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        handler = new OrderStatusHandlerExecute();
        tradeService = mock(TradeService.class);
        ReflectionTestUtils.setField(handler, "tradeService", tradeService);
    }

    /**
     * 验证创建订单时零实付金额订单自动支付。
     */
    @Test
    void orderCreateAutoPaysWhenFlowPriceIsZero() {
        TradeDTO tradeDTO = new TradeDTO(CartTypeEnum.BUY_NOW);
        tradeDTO.setSn("TRADE-001");
        PriceDetailDTO priceDetail = tradeDTO.getPriceDetailDTO();
        priceDetail.setFlowPrice(java.math.BigDecimal.ZERO);
        priceDetail.setGiftCardPrice(new java.math.BigDecimal("0"));

        handler.orderCreate(tradeDTO);

        verify(tradeService).payTrade("TRADE-001", PaymentMethodEnum.BANK_TRANSFER.name(), "-1");
    }

    /**
     * 礼品卡完全覆盖现金时保留礼品卡支付标记，不当作无实际付款的普通零元订单。
     */
    @Test
    void orderCreateUsesGiftCardMethodWhenFullyCovered() {
        TradeDTO trade = new TradeDTO(CartTypeEnum.BUY_NOW);
        trade.setSn("TRADE-GIFT");
        trade.getPriceDetailDTO().setGoodsPrice(java.math.BigDecimal.valueOf(10D));
        trade.getPriceDetailDTO().setGiftCardPrice(new java.math.BigDecimal("10.00"));

        handler.orderCreate(trade);

        verify(tradeService).payTrade("TRADE-GIFT", PaymentMethodEnum.NOT_ACTUALLY_PAID.name(), "-1");
    }

    /**
     * 礼品卡抵扣后仍差一分钱时不得自动推进支付。
     */
    @Test
    void orderCreateDoesNotAutoPayCashRemainder() {
        TradeDTO trade = new TradeDTO(CartTypeEnum.BUY_NOW);
        trade.getPriceDetailDTO().setGoodsPrice(java.math.BigDecimal.valueOf(10D));
        trade.getPriceDetailDTO().setGiftCardPrice(new java.math.BigDecimal("9.99"));

        handler.orderCreate(trade);

        verifyNoInteractions(tradeService);
    }
}
