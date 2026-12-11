package cn.lili.event.impl;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.event.AfterSaleStatusChangeEvent;
import cn.lili.event.TradeEvent;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.entity.vo.AfterSaleSearchParams;
import cn.lili.modules.order.aftersale.service.AfterSaleService;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.enums.RefundStatusEnum;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.TradeService;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * 订单状态处理类
 *
 * @author Chopper
 * @since 2020-07-03 11:20
 **/
@Service
@Slf4j
@RequiredArgsConstructor
public class OrderStatusHandlerExecute implements TradeEvent, AfterSaleStatusChangeEvent {

    /** 交易单服务 */
    private final TradeService tradeService;
    /** 订单明细服务 */
    private final OrderItemService orderItemService;
    /** 订单服务 */
    private final OrderService orderService;
    /** 售后业务服务 */
    private final AfterSaleService afterSaleService;

    @Override
    public void orderCreate(TradeDTO tradeDTO) {
        // 提货卡在兑换事务内已支付，消费重试不得重复支付。
        if (tradeDTO.getPickupCardId() != null) return;
        // 应付现金为 0 时自动推进为已支付（优惠券/积分/礼品卡等抵扣后无需走收银台）
        if (tradeDTO.getPriceDetailDTO().getFlowPrice().signum() <= 0) {
            String paymentMethod = PaymentMethodEnum.BANK_TRANSFER.name();
            java.math.BigDecimal giftCardPrice = tradeDTO.getPriceDetailDTO().getGiftCardPrice();
            if (giftCardPrice != null && giftCardPrice.signum() > 0) {
                paymentMethod = PaymentMethodEnum.NOT_ACTUALLY_PAID.name();
            }
            tradeService.payTrade(tradeDTO.getSn(), paymentMethod, "-1");
        }

    }

    /**
     * 售后状态变更回调：仅在售后完成（COMPLETE）时按该订单全部已完成售后单幂等重算子单累计实际退款金额
     * 与退款状态，并在整笔订单商品全部退款完成时自动关闭订单；避免与申请阶段重复累加及 MQ 重复消费放大金额。
     *
     * @param afterSale 售后单
     */
    @Override
    public void afterSaleStatusChange(AfterSale afterSale) {
        if (afterSale == null || !AfterSaleStatusEnum.COMPLETE.name().equals(afterSale.getServiceStatus())) {
            return;
        }
        Order order = orderService.getBySn(afterSale.getOrderSn());
        OrderItem orderItem = orderItemService.getBySn(afterSale.getOrderItemSn());
        if (order == null || orderItem == null) {
            return;
        }

        // 获取订单下全部已完成售后单，统一用于子单实退金额幂等汇总与整单退尽判断
        AfterSaleSearchParams saleSearchParams = new AfterSaleSearchParams();
        saleSearchParams.setOrderSn(afterSale.getOrderSn());
        saleSearchParams.setServiceStatus(AfterSaleStatusEnum.COMPLETE.name());
        List<AfterSale> completedSales = afterSaleService.exportAfterSaleOrder(saleSearchParams);
        if (completedSales == null) {
            completedSales = Collections.emptyList();
        }

        BigDecimal itemRefundTotal = calculateCompletedItemRefundPrice(afterSale, completedSales);
        int completedItemNum = calculateCompletedItemNum(afterSale, completedSales);
        if (orderItem.getNum() != null && completedItemNum >= orderItem.getNum()) {
            orderItem.setIsRefund(RefundStatusEnum.ALL_REFUND.name());
        } else {
            orderItem.setIsRefund(RefundStatusEnum.PART_REFUND.name());
        }
        orderItem.setRefundPrice(itemRefundTotal);
        orderItemService.updateByAfterSale(orderItem);

        // 统计整笔订单已完成售后的总退货数量
        int returnCount = calculateCompletedOrderNum(afterSale, completedSales);
        int deliverCount = order.getGoodsNum() == null ? 0 : order.getGoodsNum();
        if (deliverCount > 0 && returnCount >= deliverCount) {
            orderService.systemCancel(afterSale.getOrderSn(), "订单货物全部退款", false);
        }
    }

    /**
     * 按当前子单所有已完成售后单的 actualRefundPrice 幂等汇总子单累计实退金额。
     * 若查询结果尚未包含当前售后单，则补入当前售后单实际退款额，避免漏算或重复叠加。
     *
     * @param currentAfterSale 当前触发事件的已完成售后单
     * @param completedSales   订单下全部已完成售后单列表
     * @return 子单累计实际退款金额（元）
     */
    private BigDecimal calculateCompletedItemRefundPrice(AfterSale currentAfterSale, List<AfterSale> completedSales) {
        BigDecimal total = BigDecimal.ZERO;
        boolean matchedCurrent = false;
        for (AfterSale sale : completedSales) {
            if (!Objects.equals(currentAfterSale.getOrderItemSn(), sale.getOrderItemSn())) {
                continue;
            }
            if (Objects.equals(currentAfterSale.getSn(), sale.getSn())) {
                matchedCurrent = true;
            }
            total = CurrencyUtil.addMoney(total, safeRefundAmount(sale));
        }
        if (!matchedCurrent) {
            total = CurrencyUtil.addMoney(total, safeRefundAmount(currentAfterSale));
        }
        return total;
    }

    /**
     * 按当前子单所有已完成售后单汇总已完成退货数量，用于准确判定全部退款或部分退款。
     *
     * @param currentAfterSale 当前触发事件的已完成售后单
     * @param completedSales   订单下全部已完成售后单列表
     * @return 子单已完成退货件数
     */
    private int calculateCompletedItemNum(AfterSale currentAfterSale, List<AfterSale> completedSales) {
        int totalNum = 0;
        boolean matchedCurrent = false;
        for (AfterSale sale : completedSales) {
            if (!Objects.equals(currentAfterSale.getOrderItemSn(), sale.getOrderItemSn())) {
                continue;
            }
            if (Objects.equals(currentAfterSale.getSn(), sale.getSn())) {
                matchedCurrent = true;
            }
            totalNum += sale.getNum() == null ? 0 : sale.getNum();
        }
        if (!matchedCurrent) {
            totalNum += currentAfterSale.getNum() == null ? 0 : currentAfterSale.getNum();
        }
        return totalNum;
    }

    /**
     * 汇总整笔订单已完成售后的总件数，兼容列表尚未包含当前售后单的边界情况。
     *
     * @param currentAfterSale 当前触发事件的已完成售后单
     * @param completedSales   订单下全部已完成售后单列表
     * @return 整笔订单已完成售后总件数
     */
    private int calculateCompletedOrderNum(AfterSale currentAfterSale, List<AfterSale> completedSales) {
        int totalNum = 0;
        boolean matchedCurrent = false;
        for (AfterSale sale : completedSales) {
            if (Objects.equals(currentAfterSale.getSn(), sale.getSn())) {
                matchedCurrent = true;
            }
            totalNum += sale.getNum() == null ? 0 : sale.getNum();
        }
        if (!matchedCurrent) {
            totalNum += currentAfterSale.getNum() == null ? 0 : currentAfterSale.getNum();
        }
        return totalNum;
    }

    /**
     * 读取售后单实际退款金额，实际退款金额为空时回退为申请退款金额或 0。
     *
     * @param sale 售后单
     * @return 非空退款金额（元）
     */
    private BigDecimal safeRefundAmount(AfterSale sale) {
        if (sale == null) {
            return BigDecimal.ZERO;
        }
        if (sale.getActualRefundPrice() != null) {
            return sale.getActualRefundPrice();
        }
        return sale.getApplyRefundPrice() == null ? BigDecimal.ZERO : sale.getApplyRefundPrice();
    }
}
