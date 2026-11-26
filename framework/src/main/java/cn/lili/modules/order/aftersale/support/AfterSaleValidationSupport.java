package cn.lili.modules.order.aftersale.support;

import cn.hutool.core.collection.CollUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.OperationalJudgment;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.BeanUtil;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.appointment.service.AppointmentService;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.entity.dto.AfterSaleDTO;
import cn.lili.modules.order.aftersale.mapper.AfterSaleMapper;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.entity.enums.OrderItemAfterSaleStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.order.entity.enums.RefundStatusEnum;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.trade.entity.enums.AfterSaleRefundWayEnum;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import cn.lili.modules.order.trade.entity.enums.AfterSaleTypeEnum;
import cn.lili.modules.promotion.service.PickupCardOrderService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.List;
import java.util.Objects;

/**
 * 售后申请校验、退款额度计算与售后单构建支持类。
 * 统一处理电子卡券/提货卡禁用、预约订单退款限额、历史已退金额累计扣减与审单金额上限核验。
 *
 * @author Bulbasaur
 * @since 2026-11-13
 */
@Component
@RequiredArgsConstructor
public class AfterSaleValidationSupport {

    private final OrderService orderService;
    private final OrderItemService orderItemService;
    private final AppointmentService appointmentService;
    private final PickupCardOrderService pickupCardOrderService;

    /**
     * 检查当前订单状态与商品项是否满足申请指定类型售后的全部前置条件。
     *
     * @param afterSaleMapper 售后持久层映射器
     * @param afterSaleDTO    售后申请参数
     */
    public void checkAfterSaleType(AfterSaleMapper afterSaleMapper, AfterSaleDTO afterSaleDTO) {
        if (null == afterSaleDTO || CharSequenceUtil.isEmpty(afterSaleDTO.getOrderItemSn())) {
            throw new ServiceException(ResultCode.ORDER_NOT_EXIST);
        }

        OrderItem orderItem = orderItemService.getBySn(afterSaleDTO.getOrderItemSn());
        Order order = orderService.getBySn(orderItem.getOrderSn());
        rejectECouponAfterSale(order);
        validateAppointmentAfterSale(order);

        if (appointmentService.isAppointmentOrder(order)
                && OrderItemAfterSaleStatusEnum.NEW.name().equals(orderItem.getAfterSaleStatus())) {
            orderItem.setAfterSaleStatus(OrderItemAfterSaleStatusEnum.NOT_APPLIED.name());
        }
        if (!orderItem.getAfterSaleStatus().equals(OrderItemAfterSaleStatusEnum.NOT_APPLIED.name())
                && !orderItem.getAfterSaleStatus().equals(OrderItemAfterSaleStatusEnum.PART_AFTER_SALE.name())) {
            throw new ServiceException(ResultCode.AFTER_SALES_BAN);
        }

        if (afterSaleDTO.getNum() == null || afterSaleDTO.getNum() <= 0) {
            throw new ServiceException(ResultCode.AFTER_GOODS_NUMBER_ERROR);
        }

        int returnedNum = orderItem.getReturnGoodsNumber() == null ? 0 : orderItem.getReturnGoodsNumber();
        if (afterSaleDTO.getNum() > (orderItem.getNum() - returnedNum)) {
            throw new ServiceException(ResultCode.AFTER_GOODS_NUMBER_ERROR);
        }

        if (OrderStatusEnum.CANCELLED.name().equals(order.getOrderStatus())
                || RefundStatusEnum.ALL_REFUND.name().equals(orderItem.getIsRefund())) {
            throw new ServiceException(ResultCode.AFTER_SALES_BAN);
        }

        BigDecimal itemFlowPrice = getItemFlowPrice(orderItem);
        BigDecimal alreadyRefundPrice = calculateRefundedPrice(afterSaleMapper, orderItem.getSn(), null);
        BigDecimal remainingRefundPrice = CurrencyUtil.subMoney(itemFlowPrice, alreadyRefundPrice).max(BigDecimal.ZERO);
        if (remainingRefundPrice.signum() <= 0) {
            throw new ServiceException(ResultCode.AFTER_SALES_PRICE_ERROR);
        }
        if (afterSaleDTO.getApplyRefundPrice() != null) {
            if (afterSaleDTO.getApplyRefundPrice().signum() < 0
                    || afterSaleDTO.getApplyRefundPrice().setScale(2, RoundingMode.HALF_UP)
                    .compareTo(remainingRefundPrice.setScale(2, RoundingMode.HALF_UP)) > 0) {
                throw new ServiceException(ResultCode.AFTER_SALES_PRICE_ERROR);
            }
        }
        if (OrderTypeEnum.APPOINTMENT.name().equals(order.getOrderType())) {
            if (!AfterSaleTypeEnum.RETURN_MONEY.name().equals(afterSaleDTO.getServiceType())) {
                throw new ServiceException(ResultCode.AFTER_SALES_BAN);
            }
            BigDecimal applyAmount = afterSaleDTO.getApplyRefundPrice() == null ? BigDecimal.ZERO : afterSaleDTO.getApplyRefundPrice();
            appointmentService.validateBuyerAfterSaleAmount(order.getSn(), applyAmount);
        }

        AfterSaleTypeEnum afterSaleTypeEnum = AfterSaleTypeEnum.valueOf(afterSaleDTO.getServiceType());
        switch (afterSaleTypeEnum) {
            case RETURN_MONEY:
                if (!PayStatusEnum.PAID.name().equals(order.getPayStatus())) {
                    throw new ServiceException(ResultCode.AFTER_SALES_BAN);
                }
                this.checkAfterSaleReturnMoneyParam(afterSaleDTO);
                break;
            case RETURN_GOODS:
                boolean availableStatus = CharSequenceUtil.equalsAny(order.getOrderStatus(),
                        OrderStatusEnum.DELIVERED.name(), OrderStatusEnum.COMPLETED.name());
                if (!PayStatusEnum.PAID.name().equals(order.getPayStatus()) && availableStatus) {
                    throw new ServiceException(ResultCode.AFTER_SALES_BAN);
                }
                break;
            default:
                break;
        }
    }

    /**
     * 审核通过售后单时校验实际退款金额不超过当前订单项及整笔订单的剩余可退余额。
     *
     * @param afterSaleMapper   售后持久层映射器
     * @param afterSale         待审核售后单
     * @param actualRefundPrice 审核实际退款金额
     */
    public void validateReviewRefundPrice(AfterSaleMapper afterSaleMapper, AfterSale afterSale, BigDecimal actualRefundPrice) {
        if (actualRefundPrice == null || actualRefundPrice.signum() < 0) {
            throw new ServiceException(ResultCode.AFTER_SALES_PRICE_ERROR);
        }
        BigDecimal otherRefundedPrice = calculateRefundedPrice(afterSaleMapper, afterSale.getOrderItemSn(), afterSale.getSn());
        BigDecimal remainingItemAllowed = CurrencyUtil.subMoney(afterSale.getFlowPrice(), otherRefundedPrice).max(BigDecimal.ZERO);
        if (actualRefundPrice.setScale(2, RoundingMode.HALF_UP)
                .compareTo(remainingItemAllowed.setScale(2, RoundingMode.HALF_UP)) > 0) {
            throw new ServiceException(ResultCode.AFTER_SALES_PRICE_ERROR);
        }

        Order order = orderService.getBySn(afterSale.getOrderSn());
        if (order != null) {
            BigDecimal orderFlowPrice = order.getFlowPrice() == null ? BigDecimal.ZERO : order.getFlowPrice();
            if (order.getPriceDetailDTO() != null && order.getPriceDetailDTO().getGiftCardPrice() != null) {
                // 订单现金与礼品卡金额按十进制相加，沿用每步两位小数的退款上限口径。
                orderFlowPrice = CurrencyUtil.addMoney(orderFlowPrice, order.getPriceDetailDTO().getGiftCardPrice());
            }
            BigDecimal otherOrderRefunded = calculateOrderRefundedPrice(afterSaleMapper, afterSale.getOrderSn(), afterSale.getSn());
            BigDecimal remainingOrderAllowed = CurrencyUtil.subMoney(orderFlowPrice, otherOrderRefunded).max(BigDecimal.ZERO);
            if (actualRefundPrice.setScale(2, RoundingMode.HALF_UP)
                    .compareTo(remainingOrderAllowed.setScale(2, RoundingMode.HALF_UP)) > 0) {
                throw new ServiceException(ResultCode.AFTER_SALES_PRICE_ERROR);
            }
        }
    }

    /**
     * 根据订单项信息与申请参数构建待落库的售后单实体，并精确核算申请退款金额。
     *
     * @param afterSaleMapper 售后持久层映射器
     * @param afterSaleDTO    售后申请参数
     * @return 构建完成待持久化的售后单
     */
    public AfterSale buildNewAfterSale(AfterSaleMapper afterSaleMapper, AfterSaleDTO afterSaleDTO) {
        AuthUser tokenUser = Objects.requireNonNull(UserContext.getCurrentUser());

        AfterSale afterSale = new AfterSale();
        BeanUtil.copyProperties(afterSaleDTO, afterSale);
        afterSale.setMemberId(tokenUser.getId());
        afterSale.setMemberName(tokenUser.getNickName());

        OrderItem orderItem = orderItemService.getBySn(afterSaleDTO.getOrderItemSn());
        Order order = OperationalJudgment.judgment(orderService.getBySn(orderItem.getOrderSn()));

        BigDecimal flowPrice = getItemFlowPrice(orderItem);
        afterSale.setStoreId(order.getStoreId());
        afterSale.setStoreName(order.getStoreName());
        afterSale.setGoodsImage(orderItem.getImage());
        afterSale.setGoodsName(orderItem.getGoodsName());
        afterSale.setSpecs(orderItem.getSpecs());
        afterSale.setFlowPrice(flowPrice);

        afterSale.setTradeSn(order.getTradeSn());
        afterSale.setOrderSn(order.getSn());
        afterSale.setPayOrderNo(order.getPayOrderNo());
        afterSale.setOrderItemSn(orderItem.getSn());
        afterSale.setServiceStatus(AfterSaleStatusEnum.APPLY.name());
        afterSale.setSn(SnowFlake.createStr("A"));

        if (afterSaleDTO.getImages() != null) {
            afterSale.setAfterSaleImage(afterSaleDTO.getImages());
        }

        BigDecimal alreadyRefundPrice = calculateRefundedPrice(afterSaleMapper, orderItem.getSn(), null);
        BigDecimal remainingRefundPrice = CurrencyUtil.subMoney(flowPrice, alreadyRefundPrice).max(BigDecimal.ZERO);
        int returnedGoodsNum = orderItem.getReturnGoodsNumber() == null ? 0 : orderItem.getReturnGoodsNumber();
        int remainingGoodsNum = orderItem.getNum() - returnedGoodsNum;

        if (OrderTypeEnum.APPOINTMENT.name().equals(order.getOrderType()) && afterSaleDTO.getApplyRefundPrice() != null) {
            afterSale.setApplyRefundPrice(afterSaleDTO.getApplyRefundPrice());
        } else if (afterSale.getNum().equals(remainingGoodsNum)) {
            // 最后剩余商品直接退剩余额度；其余申请先将单件金额HALF_UP到分再乘数量，保留原尾差规则。
            afterSale.setApplyRefundPrice(remainingRefundPrice.min(flowPrice));
        } else {
            BigDecimal utilPrice = orderItem.getNum() == 0 ? BigDecimal.ZERO : flowPrice.divide(BigDecimal.valueOf(orderItem.getNum()), 2, RoundingMode.HALF_UP);
            BigDecimal applyPrice = utilPrice.multiply(BigDecimal.valueOf(afterSale.getNum())).setScale(2, RoundingMode.HALF_UP);
            afterSale.setApplyRefundPrice(applyPrice.min(remainingRefundPrice));
        }
        return afterSale;
    }

    /**
     * 电子卡券及提货卡兑换订单不支持买家售后。
     *
     * @param order 订单实体
     */
    public void rejectECouponAfterSale(Order order) {
        if (order != null && pickupCardOrderService.isPickupOrder(order.getSn())) {
            throw new ServiceException(ResultCode.AFTER_SALES_BAN, "提货卡兑换订单不支持退款或退货");
        }
        if (order != null && OrderTypeEnum.E_COUPON.name().equals(order.getOrderType())) {
            throw new ServiceException(ResultCode.CARD_KEY_E_COUPON_NO_AFTER_SALE);
        }
    }

    /**
     * 预约订单售后校验：仅已支付且未服务完结可申请。
     *
     * @param order 订单实体
     */
    public void validateAppointmentAfterSale(Order order) {
        if (!appointmentService.isAppointmentOrder(order)) {
            return;
        }
        if (!PayStatusEnum.PAID.name().equals(order.getPayStatus())) {
            throw new ServiceException(ResultCode.APPOINTMENT_AFTER_SALE_UNPAID);
        }
        if (!appointmentService.canApplyBuyerAfterSale(order.getSn())) {
            throw new ServiceException(ResultCode.APPOINTMENT_AFTER_SALE_SERVICE_COMPLETE);
        }
    }

    /**
     * 检测线下退款账户信息完整性。
     *
     * @param afterSaleDTO 售后DTO
     */
    private void checkAfterSaleReturnMoneyParam(AfterSaleDTO afterSaleDTO) {
        if (AfterSaleRefundWayEnum.OFFLINE.name().equals(afterSaleDTO.getRefundWay())) {
            boolean emptyBankParam = CharSequenceUtil.isEmpty(afterSaleDTO.getBankDepositName())
                    || CharSequenceUtil.isEmpty(afterSaleDTO.getBankAccountName())
                    || CharSequenceUtil.isEmpty(afterSaleDTO.getBankAccountNumber());
            if (emptyBankParam) {
                throw new ServiceException(ResultCode.RETURN_MONEY_OFFLINE_BANK_ERROR);
            }
        }
    }

    /**
     * 获取订单商品项总实付口径（现金流水+礼品卡抵扣）。
     *
     * @param orderItem 订单商品项
     * @return 商品项实付总金额
     */
    public BigDecimal getItemFlowPrice(OrderItem orderItem) {
        BigDecimal flowPrice = orderItem.getFlowPrice() == null ? BigDecimal.ZERO : orderItem.getFlowPrice();
        PriceDetailDTO priceDetailDTO = orderItem.getPriceDetailDTO();
        if (priceDetailDTO != null && priceDetailDTO.getGiftCardPrice() != null) {
            flowPrice = CurrencyUtil.addMoney(flowPrice, priceDetailDTO.getGiftCardPrice());
        }
        return flowPrice;
    }

    /**
     * 统计指定订单商品项历史有效售后的已申请/已退总金额。
     *
     * @param afterSaleMapper    售后持久层映射器
     * @param orderItemSn        订单项编号
     * @param excludeAfterSaleSn 需排除的售后单号（审单时排除自身）
     * @return 累计已占用退款金额
     */
    public BigDecimal calculateRefundedPrice(AfterSaleMapper afterSaleMapper, String orderItemSn, String excludeAfterSaleSn) {
        LambdaQueryWrapper<AfterSale> queryWrapper = buildActiveAfterSaleQuery(excludeAfterSaleSn)
                .eq(AfterSale::getOrderItemSn, orderItemSn);
        return sumRefundedAmount(afterSaleMapper, queryWrapper);
    }

    /**
     * 统计整笔订单历史有效售后的已申请/已退总金额。
     *
     * @param afterSaleMapper    售后持久层映射器
     * @param orderSn            订单编号
     * @param excludeAfterSaleSn 需排除的售后单号
     * @return 整单累计已占用退款金额
     */
    public BigDecimal calculateOrderRefundedPrice(AfterSaleMapper afterSaleMapper, String orderSn, String excludeAfterSaleSn) {
        LambdaQueryWrapper<AfterSale> queryWrapper = buildActiveAfterSaleQuery(excludeAfterSaleSn)
                .eq(AfterSale::getOrderSn, orderSn);
        return sumRefundedAmount(afterSaleMapper, queryWrapper);
    }

    /**
     * 仅统计有效申请、处理中及已完成售后，审核时排除自身，拒绝或取消不占用退款额度。
     * @param excludeAfterSaleSn 排除的售后单号，空值表示不排除
     * @return 有效售后查询条件
     */
    private LambdaQueryWrapper<AfterSale> buildActiveAfterSaleQuery(String excludeAfterSaleSn) {
        LambdaQueryWrapper<AfterSale> queryWrapper = new LambdaQueryWrapper<AfterSale>()
                .in(AfterSale::getServiceStatus,
                        AfterSaleStatusEnum.APPLY.name(),
                        AfterSaleStatusEnum.PASS.name(),
                        AfterSaleStatusEnum.BUYER_RETURN.name(),
                        AfterSaleStatusEnum.SELLER_CONFIRM.name(),
                        AfterSaleStatusEnum.WAIT_REFUND.name(),
                        AfterSaleStatusEnum.COMPLETE.name());
        if (CharSequenceUtil.isNotEmpty(excludeAfterSaleSn)) {
            queryWrapper.ne(AfterSale::getSn, excludeAfterSaleSn);
        }
        return queryWrapper;
    }

    /**
     * 实际退款优先，尚未审核时使用申请额；只累计正值，沿用每步HALF_UP到分的预算口径。
     * @param afterSaleMapper 售后映射器
     * @param queryWrapper 已限定有效状态及归属的查询条件
     * @return 已占用额度，单位元
     */
    private BigDecimal sumRefundedAmount(AfterSaleMapper afterSaleMapper, LambdaQueryWrapper<AfterSale> queryWrapper) {
        List<AfterSale> list = afterSaleMapper.selectList(queryWrapper);
        if (CollUtil.isEmpty(list)) {
            return BigDecimal.ZERO;
        }
        BigDecimal total = BigDecimal.ZERO;
        for (AfterSale a : list) {
            BigDecimal price = a.getActualRefundPrice() != null ? a.getActualRefundPrice() : a.getApplyRefundPrice();
            if (price != null && price.signum() > 0) {
                total = CurrencyUtil.addMoney(total, price);
            }
        }
        return total;
    }
}
