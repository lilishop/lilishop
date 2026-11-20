package cn.lili.modules.payment.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.context.UserContext;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.mapper.AfterSaleMapper;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.mapper.OrderItemMapper;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.TradeService;
import cn.lili.modules.payment.entity.dto.PaymentSuccessQuery;
import cn.lili.modules.payment.entity.vo.PaymentSuccessViewVO;
import cn.lili.modules.payment.service.PaymentSuccessPageService;
import cn.lili.modules.payment.support.PaymentSuccessSettings;
import cn.lili.modules.system.entity.dto.PaymentSuccessSetting;
import cn.lili.modules.wallet.entity.dos.Recharge;
import cn.lili.modules.wallet.mapper.RechargeMapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.time.Duration;
import java.util.*;
import java.util.stream.Collectors;

/**
 * 支付成功页应用实现。金额只取当前买家已支付订单快照，合并交易只核算本交易，
 * 退款中或已退款订单整单退出推广资格；推广不限制实付金额，不修改订单、不发券、不参与支付事务。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@Service
@RequiredArgsConstructor
@Slf4j
public class PaymentSuccessPageServiceImpl implements PaymentSuccessPageService {
    private final OrderService orderService;
    private final TradeService tradeService;
    private final OrderItemMapper orderItemMapper;
    private final AfterSaleMapper afterSaleMapper;
    private final PaymentSuccessSettings settings;
    private final RechargeMapper rechargeMapper;

    /**
     * 验证归属后查询安全视图。待确认或关闭不推荐，普通已支付订单才有推广资格。
     * @param query 已校验格式的支付上下文，不含客户端金额
     * @return 当前支付状态及适用内容
     * @throws ServiceException 支付记录不存在或属于其他买家
     */
    @Override
    public PaymentSuccessViewVO view(PaymentSuccessQuery query) {
        String memberId = UserContext.getCurrentUser().getId();
        if ("RECHARGE".equals(query.getOrderType())) return rechargeResult(query.getSn(), memberId);
        List<Order> orders;
        boolean tradePaid = true;
        if ("TRADE".equals(query.getOrderType())) {
            Trade trade = tradeService.getBySn(query.getSn());
            if (trade == null || !memberId.equals(trade.getMemberId())) throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
            orders = orderService.getByTradeSn(query.getSn());
            tradePaid = "PAID".equals(trade.getPayStatus());
        } else if ("ORDER".equals(query.getOrderType())) {
            Order order = orderService.getBySn(query.getSn());
            if (order == null || !memberId.equals(order.getMemberId())) throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
            orders = List.of(order);
        } else {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        if (orders == null || orders.isEmpty() || orders.stream().anyMatch(order -> !memberId.equals(order.getMemberId()))) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        PaymentSuccessViewVO result = new PaymentSuccessViewVO();
        if (orders.stream().allMatch(order -> "CANCELLED".equals(order.getOrderStatus()) || "CANCEL".equals(order.getPayStatus()))) {
            result.setStatus("CLOSED");
            return result;
        }
        if (!tradePaid || orders.stream().anyMatch(order -> !"PAID".equals(order.getPayStatus())
                && !"CANCELLED".equals(order.getOrderStatus()) && !"CANCEL".equals(order.getPayStatus()))) return result;
        result.setStatus("PAID");
        List<Order> paidOrders = orders.stream().filter(order -> "PAID".equals(order.getPayStatus())).toList();
        result.setAmount(paidOrders.stream().map(this::amount).reduce(BigDecimal.ZERO, BigDecimal::add));
        result.setPaymentMethod(paidOrders.getFirst().getPaymentMethod());

        List<String> orderSns = paidOrders.stream().map(Order::getSn).toList();
        List<OrderItem> items;
        try {
            items = orderItemMapper.selectList(new LambdaQueryWrapper<OrderItem>().in(OrderItem::getOrderSn, orderSns));
        } catch (RuntimeException ex) {
            log.warn("支付成功页订单项查询失败，保留支付结果", ex);
            return result;
        }
        Set<String> purchased = items.stream().map(OrderItem::getGoodsId).filter(Objects::nonNull).collect(Collectors.toSet());
        PaymentSuccessSetting config;
        try {
            config = settings.read();
        } catch (RuntimeException ex) {
            log.warn("支付成功页配置读取失败，保留支付结果", ex);
            return result;
        }
        result.setGoodsTitle(config.getGoodsTitle());
        try {
            result.setGoods(settings.recommend(config, purchased));
        } catch (RuntimeException ex) {
            // 推荐是支付后的附属展示，查询失败不得掩盖已确认支付结果。
            log.warn("支付成功页推荐商品查询失败", ex);
        }
        long now = System.currentTimeMillis();
        // 推广统一覆盖H5、小程序和APP，旧配置中的渠道限制不再参与资格判定。
        if (!Boolean.TRUE.equals(config.getPromotionEnabled())
                || config.getStartTime() == null || config.getEndTime() == null || now < config.getStartTime() || now >= config.getEndTime()) return result;

        Set<String> refundOrders = items.stream().filter(item -> !"NO_REFUND".equals(item.getIsRefund()) || item.getRefundPrice() > 0)
                .map(OrderItem::getOrderSn).collect(Collectors.toSet());
        // 正在申请退款尚未写回订单项退款标记时，也不能继续参与推广。
        try {
            afterSaleMapper.selectList(new LambdaQueryWrapper<AfterSale>().in(AfterSale::getOrderSn, orderSns)
                        .notIn(AfterSale::getServiceStatus, List.of("REFUSE", "BUYER_CANCEL", "SELLER_TERMINATION")))
                .forEach(sale -> refundOrders.add(sale.getOrderSn()));
        } catch (RuntimeException ex) {
            // 无法确认退款状态时仅隐藏推广，不能影响买家查询已确认的支付结果。
            log.warn("支付成功页退款资格查询失败", ex);
            return result;
        }
        // 合并交易中只要有符合资格的已支付订单即可展示，旧金额配置不再参与判定。
        if (paidOrders.stream().anyMatch(order -> eligibleOrder(order, config, now, refundOrders))) {
            try {
                result.setPromotion(settings.target(config, true));
            } catch (RuntimeException ex) {
                log.warn("支付成功页推广目标查询失败", ex);
            }
        }
        return result;
    }

    /**
     * 按普通实物订单、支付时间、活动期和退款状态判定资格。赠品及积分等特殊订单不参与推广。
     * @param order 订单快照
     * @param config 当前推广配置
     * @param now 当前毫秒时间戳
     * @param refundOrders 正在退款或已退款的订单编号
     * @return 该订单是否具备推广资格
     */
    private boolean eligibleOrder(Order order, PaymentSuccessSetting config, long now, Set<String> refundOrders) {
        if (!"NORMAL".equals(order.getOrderType()) || "CANCELLED".equals(order.getOrderStatus()) || refundOrders.contains(order.getSn())
                || Set.of("GIFT", "POINTS", "KANJIA").contains(Objects.toString(order.getOrderPromotionType(), "")) || order.getPaymentTime() == null) return false;
        long paidAt = order.getPaymentTime().getTime();
        return paidAt >= config.getStartTime() && paidAt < config.getEndTime() && paidAt <= now && now - paidAt <= Duration.ofHours(24).toMillis();
    }

    /**
     * 读取订单已存实付，空值、负数和非有限数显示为0；不重算优惠或变更账务口径。
     * @param order 已支付订单
     * @return 元单位非负实付金额
     */
    private BigDecimal amount(Order order) {
        Double price = order.getFlowPrice();
        return price == null || !Double.isFinite(price) || price < 0 ? BigDecimal.ZERO : BigDecimal.valueOf(price);
    }

    /**
     * 充值返回仅确认本人充值结果，既不推荐商品也不参与支付后推广。
     * @param sn 充值单号
     * @param memberId 当前买家ID
     * @return 充值的安全支付结果
     */
    private PaymentSuccessViewVO rechargeResult(String sn, String memberId) {
        Recharge recharge = rechargeMapper.selectOne(new LambdaQueryWrapper<Recharge>().eq(Recharge::getRechargeSn, sn));
        if (recharge == null || !memberId.equals(recharge.getMemberId())) throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        PaymentSuccessViewVO result = new PaymentSuccessViewVO();
        if ("PAID".equals(recharge.getPayStatus())) {
            result.setStatus("PAID");
            result.setAmount(BigDecimal.valueOf(recharge.getRechargeMoney()));
            result.setPaymentMethod(recharge.getRechargeWay());
        } else if ("CANCEL".equals(recharge.getPayStatus())) result.setStatus("CLOSED");
        return result;
    }
}
