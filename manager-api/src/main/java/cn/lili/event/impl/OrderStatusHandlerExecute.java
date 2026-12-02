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

import java.util.List;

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

    @Override
    public void afterSaleStatusChange(AfterSale afterSale) {
        Order order = orderService.getBySn(afterSale.getOrderSn());
        OrderItem orderItem = orderItemService.getBySn(afterSale.getOrderItemSn());

        if (afterSale.getServiceStatus().equals(AfterSaleStatusEnum.COMPLETE.name())) {
            if (orderItem.getReturnGoodsNumber().equals(orderItem.getNum())) {
                orderItem.setIsRefund(RefundStatusEnum.ALL_REFUND.name());
            } else {
                orderItem.setIsRefund(RefundStatusEnum.PART_REFUND.name());
            }
            orderItem.setRefundPrice(CurrencyUtil.addMoney(afterSale.getActualRefundPrice(), orderItem.getRefundPrice()));
            orderItemService.updateByAfterSale(orderItem);

            //循环订单货物，判断是否已经全部售后
            List<OrderItem> orderItems = orderItemService.getByOrderSn(afterSale.getOrderSn());
            // 总退货数量
            int returnCount = 0;
            // 总购买数量
            int deliverCount = 0;
            //获取订单货物已完成售后的数量
            AfterSaleSearchParams saleSearchParams = new AfterSaleSearchParams();
            saleSearchParams.setOrderSn(afterSale.getOrderSn());
            saleSearchParams.setServiceStatus(AfterSaleStatusEnum.COMPLETE.name());
            List<AfterSale> afterSales = afterSaleService.exportAfterSaleOrder(saleSearchParams);
            for (AfterSale sale : afterSales) {
                returnCount += sale.getNum();
            }
            //订单货物购买总数
            deliverCount = order.getGoodsNum();
            if (returnCount == deliverCount) {
                orderService.systemCancel(afterSale.getOrderSn(),"订单货物全部退款",false);
            }

        }
    }
}
