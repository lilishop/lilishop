package cn.lili.event.impl;

import cn.lili.event.AfterSaleStatusChangeEvent;
import cn.lili.event.OrderStatusChangeEvent;
import cn.lili.event.TradeEvent;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.order.entity.dto.OrderMessage;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import cn.lili.modules.webhook.entity.enums.WebhookEventType;
import cn.lili.modules.webhook.service.WebhookDispatcherService;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

import java.util.LinkedHashMap;
import java.util.Map;

/**
 * 商城核心业务事件到 Outbound Webhook 的桥接监听器。
 * 将订单创建、支付成功、发货、完成、取消及售后状态/退款变更转换为标准化 Webhook 事件对外异步推送。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Component
@RequiredArgsConstructor
public class WebhookEventBridgeExecute implements TradeEvent, OrderStatusChangeEvent, AfterSaleStatusChangeEvent {

    /** Outbound Webhook 分发服务 */
    private final WebhookDispatcherService webhookDispatcherService;

    @Override
    public void orderCreate(TradeDTO tradeDTO) {
        if (tradeDTO == null) {
            return;
        }
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("tradeSn", tradeDTO.getSn());
        data.put("memberId", tradeDTO.getMemberId());
        data.put("memberName", tradeDTO.getMemberName());
        if (tradeDTO.getPriceDetailDTO() != null) {
            data.put("flowPrice", tradeDTO.getPriceDetailDTO().getFlowPrice());
        }
        webhookDispatcherService.publish(WebhookEventType.ORDER_CREATED.getCode(), tradeDTO.getSn(), data);
    }

    @Override
    public void orderChange(OrderMessage orderMessage) {
        if (orderMessage == null || orderMessage.getNewStatus() == null) {
            return;
        }
        WebhookEventType eventType = mapOrderEvent(orderMessage.getNewStatus());
        if (eventType == null) {
            return;
        }
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("orderSn", orderMessage.getOrderSn());
        data.put("newStatus", orderMessage.getNewStatus().name());
        data.put("paymentMethod", orderMessage.getPaymentMethod());
        webhookDispatcherService.publish(eventType.getCode(), orderMessage.getOrderSn(), data);
    }

    @Override
    public void afterSaleStatusChange(AfterSale afterSale) {
        if (afterSale == null) {
            return;
        }
        WebhookEventType eventType = AfterSaleStatusEnum.COMPLETE.name().equals(afterSale.getServiceStatus())
                ? WebhookEventType.AFTER_SALE_REFUNDED
                : WebhookEventType.AFTER_SALE_UPDATED;
        Map<String, Object> data = new LinkedHashMap<>();
        data.put("afterSaleSn", afterSale.getSn());
        data.put("orderSn", afterSale.getOrderSn());
        data.put("serviceType", afterSale.getServiceType());
        data.put("serviceStatus", afterSale.getServiceStatus());
        data.put("actualRefundPrice", afterSale.getActualRefundPrice());
        webhookDispatcherService.publish(eventType.getCode(), afterSale.getSn(), data);
    }

    /**
     * 将内部订单新状态映射为对外标准 Webhook 事件编码。
     *
     * @param newStatus 订单变更后的新状态
     * @return 对应 Webhook 事件类型，非外部关心的中间态返回 {@code null}
     */
    private WebhookEventType mapOrderEvent(OrderStatusEnum newStatus) {
        return switch (newStatus) {
            case UNDELIVERED -> WebhookEventType.ORDER_PAID;
            case DELIVERED -> WebhookEventType.ORDER_SHIPPED;
            case COMPLETED -> WebhookEventType.ORDER_COMPLETED;
            case CANCELLED -> WebhookEventType.ORDER_CANCELLED;
            default -> null;
        };
    }
}
