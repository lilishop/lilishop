package cn.lili.event.impl;

import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.entity.vo.AfterSaleSearchParams;
import cn.lili.modules.order.aftersale.service.AfterSaleService;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.entity.enums.RefundStatusEnum;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.TradeService;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * 零元交易自动支付与售后完成退款金额幂等重算测试。
 *
 * @author Mike
 * @date 2026-08-02
 */
class OrderStatusHandlerExecuteTest {

    private OrderStatusHandlerExecute handler;
    private TradeService tradeService;
    private OrderItemService orderItemService;
    private OrderService orderService;
    private AfterSaleService afterSaleService;

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        tradeService = mock(TradeService.class);
        orderItemService = mock(OrderItemService.class);
        orderService = mock(OrderService.class);
        afterSaleService = mock(AfterSaleService.class);
        handler = new OrderStatusHandlerExecute(tradeService, orderItemService, orderService, afterSaleService);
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

    /**
     * 验证售后完成事件按已完成售后单幂等汇总实际退款金额，重复消费不会出现 558 -> 1116 的双倍累计。
     */
    @Test
    void afterSaleCompleteRecomputesRefundPriceIdempotently() {
        Order order = new Order();
        order.setSn("O-100");
        order.setGoodsNum(4);

        OrderItem orderItem = new OrderItem();
        orderItem.setSn("OI-100");
        orderItem.setNum(2);
        orderItem.setReturnGoodsNumber(2);
        orderItem.setRefundPrice(new BigDecimal("558.00"));

        AfterSale completed = new AfterSale();
        completed.setSn("A-100");
        completed.setOrderSn("O-100");
        completed.setOrderItemSn("OI-100");
        completed.setNum(2);
        completed.setApplyRefundPrice(new BigDecimal("558.00"));
        completed.setActualRefundPrice(new BigDecimal("558.00"));
        completed.setServiceStatus(AfterSaleStatusEnum.COMPLETE.name());

        when(orderService.getBySn("O-100")).thenReturn(order);
        when(orderItemService.getBySn("OI-100")).thenReturn(orderItem);
        when(afterSaleService.exportAfterSaleOrder(any(AfterSaleSearchParams.class))).thenReturn(List.of(completed));

        handler.afterSaleStatusChange(completed);
        handler.afterSaleStatusChange(completed);

        assertEquals(0, new BigDecimal("558.00").compareTo(orderItem.getRefundPrice()));
        assertEquals(RefundStatusEnum.ALL_REFUND.name(), orderItem.getIsRefund());
        verify(orderItemService, times(2)).updateByAfterSale(orderItem);
    }

    /**
     * 验证同一子单多次部分退款且商家审核调整实际退款额时，累计实退额按各笔 actualRefundPrice 精确汇总。
     */
    @Test
    void afterSaleCompleteAggregatesMultiplePartialRefundsByActualAmount() {
        Order order = new Order();
        order.setSn("O-200");
        order.setGoodsNum(3);

        OrderItem orderItem = new OrderItem();
        orderItem.setSn("OI-200");
        orderItem.setNum(3);
        orderItem.setReturnGoodsNumber(2);
        orderItem.setRefundPrice(BigDecimal.ZERO);

        AfterSale first = new AfterSale();
        first.setSn("A-201");
        first.setOrderSn("O-200");
        first.setOrderItemSn("OI-200");
        first.setNum(1);
        first.setApplyRefundPrice(new BigDecimal("279.00"));
        first.setActualRefundPrice(new BigDecimal("250.00"));
        first.setServiceStatus(AfterSaleStatusEnum.COMPLETE.name());

        AfterSale second = new AfterSale();
        second.setSn("A-202");
        second.setOrderSn("O-200");
        second.setOrderItemSn("OI-200");
        second.setNum(1);
        second.setApplyRefundPrice(new BigDecimal("279.00"));
        second.setActualRefundPrice(new BigDecimal("200.00"));
        second.setServiceStatus(AfterSaleStatusEnum.COMPLETE.name());

        when(orderService.getBySn("O-200")).thenReturn(order);
        when(orderItemService.getBySn("OI-200")).thenReturn(orderItem);
        when(afterSaleService.exportAfterSaleOrder(any(AfterSaleSearchParams.class))).thenReturn(List.of(first, second));

        handler.afterSaleStatusChange(second);

        assertEquals(0, new BigDecimal("450.00").compareTo(orderItem.getRefundPrice()));
        assertEquals(RefundStatusEnum.PART_REFUND.name(), orderItem.getIsRefund());
    }
}
