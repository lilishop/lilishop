package cn.lili.modules.promotion.support;

import com.alibaba.fastjson2.JSON;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.enums.ClientTypeEnum;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.mapper.OrderItemMapper;
import cn.lili.modules.order.order.mapper.TradeMapper;
import cn.lili.modules.order.trade.entity.dos.OrderLog;
import cn.lili.modules.order.trade.mapper.OrderLogMapper;
import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import cn.lili.modules.promotion.mapper.LotteryClaimMapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;
import org.springframework.transaction.annotation.Propagation;
import org.springframework.transaction.annotation.Transactional;
import java.util.Date;
import java.util.Map;
import java.util.Objects;

/**
 * 实物奖品订单衔接：提交冻结地址时创建已支付零现金订单，复用商家发货及买家收货。
 * 中奖时已预留库存，此处不再调用购物车、扣库存、付款或分销事件；收货与商家入账同事务提交。
 * 订单、交易和商品项各自使用领奖ID作固定主键，订单promotionId关联领奖，避免重复下单且无需新增表字段。
 * 发货和收货统一按订单行、领奖行顺序加锁；地址提交只在领奖行锁下插入新订单，不反向锁已有订单。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
@Component
@RequiredArgsConstructor
public class LotteryOrderSupport {
    /** 订单持久层 */
    private final OrderMapper orders;
    /** 子订单持久层 */
    private final OrderItemMapper items;
    /** 交易持久层 */
    private final TradeMapper trades;
    /** 订单日志持久层 */
    private final OrderLogMapper logs;
    /** 抽奖领奖记录持久层 */
    private final LotteryClaimMapper claims;
    /** 抽奖商家结算支撑组件 */
    private final LotterySettlementSupport settlements;

    /**
     * 在已锁定领奖行的地址提交事务中创建待发货订单，同一领奖重试复用原单，任何写入失败整体回滚。
     * 仅待发货且已有冻结地址的奖品可创建；未领取、过期和独立已发货记录不可绕过状态生成订单。
     *
     * @param claim 已锁定、已冻结收货地址的领奖记录
     * @param client 本次提交地址的客户端来源，重复请求保留首次创建订单时的来源
     * @return 对应的奖品订单
     */
    @Transactional(propagation = Propagation.MANDATORY)
    public Order create(LotteryClaim claim, ClientTypeEnum client) {
        require("PENDING_SHIPMENT".equals(claim.getStatus()) && claim.getAddressId() != null, "请先提交奖品收货地址");
        Order existing = orders.selectById(claim.getId());
        if (existing != null) {
            verifyLink(existing, claim);
            claim.setOrderSn(existing.getSn());
            return existing;
        }
        require(claim.getSettlementPrice() != null && claim.getSettlementPrice().signum() > 0, "奖品缺少中奖售价，不能生成订单");
        Date now = new Date();
        java.math.BigDecimal retailAmount = claim.getSettlementPrice();
        // 订单、交易、明细及价格快照均直接保留中奖时的十进制成交依据。

        PriceDetailDTO price = new PriceDetailDTO();
        price.setGoodsPrice(retailAmount); price.setDiscountPrice(retailAmount);
        price.setSettlementPrice(retailAmount);
        String detail = JSON.toJSONString(price);
        Order order = new Order();
        order.setId(claim.getId()); order.setSn("LO" + claim.getId()); order.setTradeSn("LT" + claim.getId());
        order.setStoreId(claim.getStoreId()); order.setStoreName(claim.getStoreName());
        order.setMemberId(claim.getMemberId()); order.setMemberName(claim.getMemberName());
        order.setOrderType("NORMAL"); order.setOrderPromotionType("LOTTERY"); order.setPromotionId(claim.getId());
        order.setOrderStatus("UNDELIVERED"); order.setDeliverStatus("UNDELIVERED"); order.setPayStatus("PAID");
        order.setPaymentMethod("NOT_ACTUALLY_PAID"); order.setPaymentTime(now); order.setDeliveryMethod("LOGISTICS");
        order.setConsigneeName(claim.getReceiverName()); order.setConsigneeMobile(claim.getReceiverMobile());
        order.setConsigneeAddressPath(claim.getAddressPath()); order.setConsigneeAddressIdPath(claim.getAddressIdPath());
        order.setConsigneeDetail(claim.getAddressDetail()); order.setGoodsNum(1);
        order.setFlowPrice(java.math.BigDecimal.ZERO); order.setGoodsPrice(retailAmount); order.setFreightPrice(java.math.BigDecimal.ZERO);
        order.setDiscountPrice(retailAmount); order.setUpdatePrice(java.math.BigDecimal.ZERO); order.setWeight(0D);
        order.setNeedReceipt(false); order.setCanReturn(false); order.setClientType(Objects.requireNonNullElse(client, ClientTypeEnum.UNKNOWN).name());
        order.setRemark("抽奖奖品：" + claim.getActivityName()); order.setPriceDetail(detail);
        Trade trade = new Trade();
        trade.setId(claim.getId()); trade.setSn(order.getTradeSn());
        trade.setMemberId(claim.getMemberId()); trade.setMemberName(claim.getMemberName());
        trade.setPaymentMethod(order.getPaymentMethod()); trade.setPayStatus("PAID");
        trade.setFlowPrice(java.math.BigDecimal.ZERO); trade.setGoodsPrice(retailAmount); trade.setFreightPrice(java.math.BigDecimal.ZERO); trade.setDiscountPrice(retailAmount);
        trade.setDeliveryMethod("LOGISTICS"); trade.setConsigneeName(claim.getReceiverName());
        trade.setConsigneeMobile(claim.getReceiverMobile()); trade.setConsigneeAddressPath(claim.getAddressPath());
        trade.setConsigneeAddressIdPath(claim.getAddressIdPath());
        OrderItem item = new OrderItem();
        item.setId(claim.getId()); item.setSn("LI" + claim.getId()); item.setOrderSn(order.getSn()); item.setTradeSn(order.getTradeSn());
        item.setGoodsId(claim.getGoodsId()); item.setSkuId(claim.getSkuId());
        item.setGoodsName(claim.getGoodsName()); item.setImage(claim.getGoodsImage());
        item.setSpecs(JSON.toJSONString(Map.of("规格", Objects.requireNonNullElse(claim.getGoodsSpecs(), "默认规格"))));
        item.setNum(1); item.setDeliverNumber(0); item.setReturnGoodsNumber(0); item.setRefundPrice(java.math.BigDecimal.ZERO); item.setIsRefund("NO_REFUND");
        item.setGoodsPrice(retailAmount); item.setUnitPrice(java.math.BigDecimal.ZERO); item.setSubTotal(java.math.BigDecimal.ZERO); item.setFlowPrice(java.math.BigDecimal.ZERO);
        item.setPromotionType("LOTTERY"); item.setPromotionId(claim.getId());
        item.setAfterSaleStatus("EXPIRED"); item.setCommentStatus("NEW"); item.setComplainStatus("EXPIRED");
        item.setPriceDetail(detail);
        require(trades.insert(trade) == 1 && orders.insert(order) == 1 && items.insert(item) == 1, "奖品订单创建失败，请重试");
        OrderLog log = new OrderLog(order.getSn(), claim.getMemberId(), "MEMBER", claim.getMemberName(), "提交领奖地址，生成抽奖奖品订单，用户实付0元");
        require(logs.insert(log) == 1, "奖品订单日志保存失败");
        claim.setOrderSn(order.getSn());
        return order;
    }

    /**
     * 只读附加已存在的奖品订单编号，未生成订单的领奖记录不伪造订单链接。
     *
     * @param claim 待展示的领奖记录
     */
    public void attach(LotteryClaim claim) {
        Order order = orders.selectById(claim.getId());
        if (order != null) { verifyLink(order, claim); claim.setOrderSn(order.getSn()); }
    }

    /**
     * 商家完成订单发货后同事务同步领奖物流；调用方已持有订单行锁，禁止另走独立发货扣库存。
     *
     * @param order 已完成发货更新的奖品订单
     */
    @Transactional(propagation = Propagation.MANDATORY)
    public void shipped(Order order) {
        LotteryClaim claim = claims.lock(order.getPromotionId());
        require(claim != null, "奖品领奖记录不存在"); verifyLink(order, claim);
        require("PENDING_SHIPMENT".equals(claim.getStatus()), "奖品状态不允许发货");
        claim.setLogisticsId(order.getLogisticsCode()); claim.setLogisticsName(order.getLogisticsName());
        claim.setLogisticsNo(order.getLogisticsNo()); claim.setShippedAt(order.getLogisticsTime()); claim.setStatus("SHIPPED");
        require(claims.updateById(claim) == 1, "奖品发货状态保存失败");
    }

    /**
     * 买家或系统确认收货时按订单行、领奖行顺序锁定，原子完成订单和领奖并按中奖售价唯一入账。
     * 仅已发货可完成，重复完成不重复记账，不触发普通商品销量、购物积分及分销奖励。
     *
     * @param candidate 已通过调用方归属校验的订单
     */
    @Transactional(propagation = Propagation.MANDATORY)
    public void complete(Order candidate) {
        Order order = orders.selectForUpdateBySn(candidate.getSn());
        require(order != null && "LOTTERY".equals(order.getOrderPromotionType()), "奖品订单不存在");
        LotteryClaim claim = claims.lock(order.getPromotionId());
        require(claim != null, "奖品领奖记录不存在"); verifyLink(order, claim);
        if ("COMPLETED".equals(order.getOrderStatus())) {
            require("COMPLETED".equals(claim.getStatus()) && claim.getSettlementFlowId() != null, "奖品收货记录不一致");
            return;
        }
        require("DELIVERED".equals(order.getOrderStatus()) && "PAID".equals(order.getPayStatus()), "奖品订单尚未发货，不能确认收货");
        Date now = new Date(); claim.setOrderSn(order.getSn());
        settlements.credit(claim, now);
        claim.setStatus("COMPLETED"); claim.setReceivedAt(now);
        order.setOrderStatus("COMPLETED"); order.setCompleteTime(now);
        require(orders.updateById(order) == 1 && claims.updateById(claim) == 1, "奖品确认收货保存失败");
    }

    /**
     * 校验固定主键对应的奖品、会员及店铺一致，不能将重复请求串到其他普通订单。
     *
     * @param order 已存在订单
     * @param claim 关联领奖记录
     */
    private void verifyLink(Order order, LotteryClaim claim) {
        require("LOTTERY".equals(order.getOrderPromotionType()) && Objects.equals(order.getPromotionId(), claim.getId())
                && Objects.equals(order.getMemberId(), claim.getMemberId()) && Objects.equals(order.getStoreId(), claim.getStoreId()), "奖品订单关联不一致，请联系管理员");
    }

    /**
     * 关键业务约束失败时终止外层事务，不能留下部分订单或结算记录。
     *
     * @param valid 是否满足约束
     * @param message 可读的失败说明
     */
    private static void require(boolean valid, String message) {
        if (!valid) throw new ServiceException(ResultCode.PARAMS_ERROR, message);
    }
}
