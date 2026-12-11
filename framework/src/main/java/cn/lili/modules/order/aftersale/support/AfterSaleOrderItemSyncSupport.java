package cn.lili.modules.order.aftersale.support;

import java.math.BigDecimal;

import cn.lili.modules.appointment.service.AppointmentService;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.enums.OrderItemAfterSaleStatusEnum;
import cn.lili.modules.order.order.entity.enums.RefundStatusEnum;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

/**
 * 售后状态变更同步支持类，负责售后单状态流转后同步更新订单商品项的退货占用数量
 * 与售后/退款状态标识，以及通知预约履约模块回补预约时段。
 *
 * @author Bulbasaur
 * @since 2026-11-13
 */
@Component
@RequiredArgsConstructor
public class AfterSaleOrderItemSyncSupport {

    /** 订单商品项服务 */
    private final OrderItemService orderItemService;

    /** 订单服务 */
    private final OrderService orderService;

    /** 预约履约服务 */
    private final AppointmentService appointmentService;

    /**
     * 根据售后单当前状态同步修改对应订单商品项的退货占用数量及售后/退款状态。
     * 申请时仅占位退货数量并标记退款中，拒绝、取消或终止时回退占用数量；
     * 实际已退金额 refund_price 统一在售后完成（COMPLETE）事件中按已完成售后单幂等汇总，
     * 避免申请阶段预累加与完成阶段事件回调重复叠加。
     *
     * @param afterSale 售后单
     */
    public void updateOrderItemAfterSaleStatus(AfterSale afterSale) {
        OrderItem orderItem = orderItemService.getOne(new LambdaQueryWrapper<OrderItem>()
                .eq(OrderItem::getOrderSn, afterSale.getOrderSn())
                .eq(OrderItem::getSkuId, afterSale.getSkuId()));
        if (orderItem == null) {
            return;
        }
        AfterSaleStatusEnum afterSaleStatusEnum = AfterSaleStatusEnum.valueOf(afterSale.getServiceStatus());
        int currentReturnNum = orderItem.getReturnGoodsNumber() == null ? 0 : orderItem.getReturnGoodsNumber();
        int applyNum = afterSale.getNum() == null ? 0 : afterSale.getNum();

        switch (afterSaleStatusEnum) {
            case APPLY:
                orderItem.setReturnGoodsNumber(currentReturnNum + applyNum);
                this.updateOrderItem(orderItem, afterSale);
                break;
            case REFUSE:
            case BUYER_CANCEL:
            case SELLER_TERMINATION:
                orderItem.setReturnGoodsNumber(Math.max(0, currentReturnNum - applyNum));
                this.updateOrderItem(orderItem, afterSale);
                break;
            default:
                break;
        }
    }

    /**
     * 预约订单售后完成时通知履约服务：部分退不关单，退尽关单并回补预约时段。
     *
     * @param afterSale 售后单
     */
    public void notifyAppointmentRefundIfNeeded(AfterSale afterSale) {
        if (!AfterSaleStatusEnum.COMPLETE.name().equals(afterSale.getServiceStatus())) {
            return;
        }
        Order order = orderService.getBySn(afterSale.getOrderSn());
        if (!appointmentService.isAppointmentOrder(order)) {
            return;
        }
        BigDecimal amount = afterSale.getActualRefundPrice() == null
                ? afterSale.getApplyRefundPrice() : afterSale.getActualRefundPrice();
        appointmentService.onRefundSuccess(afterSale.getOrderSn(), amount);
    }

    /**
     * 刷新订单商品项的售后状态及退款状态字段。
     *
     * @param orderItem 订单商品项
     * @param afterSale 售后单
     */
    private void updateOrderItem(OrderItem orderItem, AfterSale afterSale) {
        OrderItemAfterSaleStatusEnum afterSaleTypeEnum = OrderItemAfterSaleStatusEnum.valueOf(orderItem.getAfterSaleStatus());
        switch (afterSaleTypeEnum) {
            case NOT_APPLIED:
            case NEW:
            case PART_AFTER_SALE:
            case ALREADY_APPLIED:
                if (orderItem.getReturnGoodsNumber().equals(orderItem.getNum())) {
                    orderItem.setAfterSaleStatus(OrderItemAfterSaleStatusEnum.ALREADY_APPLIED.name());
                } else if (orderItem.getReturnGoodsNumber().equals(0)) {
                    orderItem.setAfterSaleStatus(OrderItemAfterSaleStatusEnum.NOT_APPLIED.name());
                } else {
                    orderItem.setAfterSaleStatus(OrderItemAfterSaleStatusEnum.PART_AFTER_SALE.name());
                }
                break;
            default:
                break;
        }

        LambdaUpdateWrapper<OrderItem> lambdaUpdateWrapper = new LambdaUpdateWrapper<OrderItem>()
                .eq(OrderItem::getSn, orderItem.getSn())
                .set(OrderItem::getAfterSaleStatus, orderItem.getAfterSaleStatus())
                .set(OrderItem::getReturnGoodsNumber, orderItem.getReturnGoodsNumber());

        if (afterSale.getServiceStatus().equals(AfterSaleStatusEnum.COMPLETE.name())) {
            if (orderItem.getReturnGoodsNumber().equals(orderItem.getNum())) {
                lambdaUpdateWrapper.set(OrderItem::getIsRefund, RefundStatusEnum.ALL_REFUND.name());
            } else {
                lambdaUpdateWrapper.set(OrderItem::getIsRefund, RefundStatusEnum.PART_REFUND.name());
            }
        } else if (afterSale.getServiceStatus().equals(AfterSaleStatusEnum.APPLY.name())) {
            lambdaUpdateWrapper.set(OrderItem::getIsRefund, RefundStatusEnum.REFUNDING.name());
        } else if (afterSale.getServiceStatus().equals(AfterSaleStatusEnum.REFUSE.name()) ||
                afterSale.getServiceStatus().equals(AfterSaleStatusEnum.BUYER_CANCEL.name()) ||
                afterSale.getServiceStatus().equals(AfterSaleStatusEnum.SELLER_TERMINATION.name())) {
            // 若该子单此前已有已完成的退款记录，撤销/拒收本次申请后应恢复为部分退款而非未退款
            String restoredRefundStatus = orderItem.getRefundPrice().signum() > 0
                    ? RefundStatusEnum.PART_REFUND.name()
                    : RefundStatusEnum.NO_REFUND.name();
            lambdaUpdateWrapper.set(OrderItem::getIsRefund, restoredRefundStatus);
        }

        orderItemService.update(lambdaUpdateWrapper);
    }
}
