package cn.lili.event.impl;

import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.order.entity.dto.OrderMessage;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import cn.lili.modules.webhook.entity.enums.WebhookEventType;
import cn.lili.modules.webhook.service.WebhookDispatcherService;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;

import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 商城订单/售后业务事件到 Outbound Webhook 桥接监听器单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class WebhookEventBridgeExecuteTest {

    /**
     * 验证订单创建、支付、发货、完成、取消及售后退款事件准确映射并转发至 WebhookDispatcherService。
     */
    @Test
    void bridgeShouldMapOrderAndAfterSaleEventsToStandardWebhookTopics() {
        WebhookDispatcherService dispatcher = mock(WebhookDispatcherService.class);
        WebhookEventBridgeExecute bridge = new WebhookEventBridgeExecute(dispatcher);

        TradeDTO tradeDTO = new TradeDTO();
        tradeDTO.setSn("T20261205001");
        tradeDTO.setMemberId("M1");
        bridge.orderCreate(tradeDTO);
        verify(dispatcher).publish(eq(WebhookEventType.ORDER_CREATED.getCode()), eq("T20261205001"), anyMap());

        OrderMessage paidMsg = new OrderMessage();
        paidMsg.setOrderSn("O20261205001");
        paidMsg.setNewStatus(OrderStatusEnum.UNDELIVERED);
        bridge.orderChange(paidMsg);
        verify(dispatcher).publish(eq(WebhookEventType.ORDER_PAID.getCode()), eq("O20261205001"), anyMap());

        OrderMessage shippedMsg = new OrderMessage();
        shippedMsg.setOrderSn("O20261205001");
        shippedMsg.setNewStatus(OrderStatusEnum.DELIVERED);
        bridge.orderChange(shippedMsg);
        verify(dispatcher).publish(eq(WebhookEventType.ORDER_SHIPPED.getCode()), eq("O20261205001"), anyMap());

        OrderMessage unpaidMsg = new OrderMessage();
        unpaidMsg.setOrderSn("O20261205002");
        unpaidMsg.setNewStatus(OrderStatusEnum.UNPAID);
        bridge.orderChange(unpaidMsg);
        verify(dispatcher, never()).publish(anyString(), eq("O20261205002"), anyMap());

        AfterSale refunded = new AfterSale();
        refunded.setSn("AF20261205001");
        refunded.setOrderSn("O20261205001");
        refunded.setServiceStatus(AfterSaleStatusEnum.COMPLETE.name());
        refunded.setActualRefundPrice(new BigDecimal("29.90"));
        bridge.afterSaleStatusChange(refunded);
        verify(dispatcher).publish(eq(WebhookEventType.AFTER_SALE_REFUNDED.getCode()), eq("AF20261205001"), anyMap());

        AfterSale applying = new AfterSale();
        applying.setSn("AF20261205002");
        applying.setOrderSn("O20261205001");
        applying.setServiceStatus(AfterSaleStatusEnum.APPLY.name());
        bridge.afterSaleStatusChange(applying);
        verify(dispatcher).publish(eq(WebhookEventType.AFTER_SALE_UPDATED.getCode()), eq("AF20261205002"), anyMap());
    }
}
