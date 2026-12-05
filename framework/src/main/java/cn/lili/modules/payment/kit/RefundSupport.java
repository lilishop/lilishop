package cn.lili.modules.payment.kit;

import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.StoreFlowService;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.promotion.service.GiftCardCashService;
import jakarta.servlet.http.HttpServletRequest;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

import java.math.BigDecimal;

/**
 * 退款支持（基于 {@link PaymentPluginRegistry} 按渠道编码路由，兼容内置及第三方 SPI 支付渠道）。
 *
 * @author Chopper
 * @since 2020-12-19 09:25
 */
@Component
@RequiredArgsConstructor
@Slf4j
public class RefundSupport {
    /** 店铺流水服务 */
    private final StoreFlowService storeFlowService;
    /** 订单服务 */
    private final OrderService orderService;
    /** 礼品卡现金回退服务 */
    private final GiftCardCashService giftCardCashService;
    /** 支付插件 SPI 注册中心 */
    private final PaymentPluginRegistry paymentPluginRegistry;

    /**
     * 售后退款（按订单原始支付渠道编码从 SPI 注册中心路由退款插件）。
     *
     * @param afterSale 售后单
     */
    public void refund(AfterSale afterSale) {
        Order order = orderService.getBySn(afterSale.getOrderSn());
        BigDecimal channelRefund = giftCardCashService.resolveChannelRefundAfterGiftCardForAfterSale(afterSale);
        if (channelRefund.signum() <= 0) {
            // 全额回卡，不调用第三方退款通道，仅记录退款流水
            storeFlowService.refundOrder(afterSale);
            return;
        }
        RefundLog refundLog = RefundLog.builder()
                .isRefund(false)
                .totalAmount(channelRefund)
                .payPrice(channelRefund)
                .memberId(afterSale.getMemberId())
                .paymentName(order.getPaymentMethod())
                .afterSaleNo(afterSale.getSn())
                .paymentReceivableNo(order.getReceivableNo())
                .outOrderNo("AF" + SnowFlake.getIdStr())
                .orderSn(afterSale.getOrderSn())
                .refundReason(afterSale.getReason())
                .build();
        Payment payment = paymentPluginRegistry.require(order.getPaymentMethod());
        payment.refund(refundLog);

        //记录退款流水
        storeFlowService.refundOrder(afterSale);
    }

    /**
     * 退款通知（内置枚举重载）。
     *
     * @param paymentMethodEnum 支付渠道
     * @param request           HTTP 请求
     */
    public void notify(PaymentMethodEnum paymentMethodEnum, HttpServletRequest request) {
        Payment payment = paymentPluginRegistry.require(paymentMethodEnum);
        payment.refundNotify(request);
    }

    /**
     * 退款通知（SPI 渠道编码重载，支持第三方支付渠道回调）。
     *
     * @param paymentMethod 支付渠道编码
     * @param request       HTTP 请求
     */
    public void notify(String paymentMethod, HttpServletRequest request) {
        Payment payment = paymentPluginRegistry.require(paymentMethod);
        payment.refundNotify(request);
    }
}
