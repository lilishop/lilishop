package cn.lili.modules.webhook.entity.enums;

import lombok.Getter;

/**
 * Outbound Webhook 标准业务事件类型枚举。
 * 定义对外推送的标准事件编码，外部订阅方可在端点配置中按逗号订阅多个事件或使用 {@code *} 订阅全部事件。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Getter
public enum WebhookEventType {

    /** 订单创建完成 */
    ORDER_CREATED("order.created", "订单创建"),
    /** 订单支付成功（待发货） */
    ORDER_PAID("order.paid", "订单支付成功"),
    /** 订单已发货 */
    ORDER_SHIPPED("order.shipped", "订单发货"),
    /** 订单确认收货完成 */
    ORDER_COMPLETED("order.completed", "订单完成"),
    /** 订单取消关闭 */
    ORDER_CANCELLED("order.cancelled", "订单取消"),
    /** 售后单状态变更 */
    AFTER_SALE_UPDATED("after_sale.updated", "售后状态变更"),
    /** 售后退款完成 */
    AFTER_SALE_REFUNDED("after_sale.refunded", "售后退款完成"),
    /** 端点连通性测试事件 */
    TEST_PING("webhook.ping", "连通性测试");

    /** 标准事件编码（用于请求头 X-Lilishop-Event 与订阅匹配） */
    private final String code;
    /** 中文事件描述 */
    private final String description;

    WebhookEventType(String code, String description) {
        this.code = code;
        this.description = description;
    }
}
