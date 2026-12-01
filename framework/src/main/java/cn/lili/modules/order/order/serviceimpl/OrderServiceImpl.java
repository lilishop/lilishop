package cn.lili.modules.order.order.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.appointment.support.AppointmentCheckoutSupport;
import cn.lili.modules.goods.support.CardKeyTradeSupport;
import cn.lili.modules.live.entity.vos.LiveRoomVO;
import cn.lili.modules.member.entity.dto.MemberAddressDTO;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.order.aop.OrderLogPoint;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dto.OrderFulfillParamsDTO;
import cn.lili.modules.order.order.entity.dto.OrderMessage;
import cn.lili.modules.order.order.entity.dto.OrderSearchParams;
import cn.lili.modules.order.order.entity.dto.OrderVerificationRecordSearchParams;
import cn.lili.modules.order.order.entity.enums.OrderPromotionTypeEnum;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.order.order.entity.vo.OrderNumVO;
import cn.lili.modules.order.order.entity.vo.OrderSimpleVO;
import cn.lili.modules.order.order.entity.vo.OrderVerificationPreviewVO;
import cn.lili.modules.order.order.entity.vo.OrderVerificationRecordVO;
import cn.lili.modules.order.order.entity.vo.PaymentLog;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.support.ECouponOrderLifecycleSupport;
import cn.lili.modules.order.order.support.OrderCreateSupport;
import cn.lili.modules.order.order.support.OrderDeliverySupport;
import cn.lili.modules.order.order.support.OrderLifecycleSupport;
import cn.lili.modules.order.order.support.OrderPaymentSupport;
import cn.lili.modules.order.order.support.OrderPintuanSupport;
import cn.lili.modules.order.order.support.OrderQuerySupport;
import cn.lili.modules.order.order.support.OrderStatusSupport;
import cn.lili.modules.order.order.support.OrderVerificationSupport;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import cn.lili.modules.system.entity.vo.Traces;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import jakarta.servlet.http.HttpServletResponse;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.multipart.MultipartFile;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;

/**
 * 子订单业务实现
 * <p>
 * 提供兼容的订单业务入口，内部委托履约编排服务及各职责组件：
 * <ul>
 *     <li>{@link OrderCreateSupport}：购物车交易单落库、实物赠品随单关联与结算暂存</li>
 *     <li>{@link OrderQuerySupport}：买家/管理端订单查询、统计、详情装配与 Excel 导出</li>
 *     <li>{@link OrderDeliverySupport}：整单/拆包发货、物流跟踪与批量发货导入导出</li>
 *     <li>{@link OrderVerificationSupport}：自提与虚拟商品核销、预览与台账分页</li>
 *     <li>{@link OrderPintuanSupport}：拼团聚合判定、模拟成团调度与成团/失败流转</li>
 *     <li>{@link OrderStatusSupport}：通用订单状态流转及状态 MQ 广播</li>
 *     <li>{@link OrderPaymentSupport}：支付记账与关单退款分摊</li>
 *     <li>{@link OrderLifecycleSupport}：通用订单完成、系统关单及对应操作日志</li>
 *     <li>{@link AppointmentCheckoutSupport}：预约支付后履约，避免依赖完整预约服务</li>
 *     <li>{@link ECouponFulfillmentService}：普通购买、满赠与拼团电子卡券的履约编排</li>
 *     <li>{@link ECouponOrderLifecycleSupport}：电子卡券完成、取消及收尾，统一记录对应操作日志</li>
 * </ul>
 *
 * @author Chopper
 * @since 2020/11/17 7:38 下午
 */
@Service
@Slf4j
@RequiredArgsConstructor
public class OrderServiceImpl implements OrderService {

    /** 订单数据访问层 */
    private final OrderMapper orderMapper;
    /** 电子卡券履约编排服务 */
    private final ECouponFulfillmentService eCouponFulfillmentService;
    /** 电子卡券订单生命周期支撑 */
    private final ECouponOrderLifecycleSupport eCouponOrderLifecycleSupport;
    /** 通用订单生命周期支撑 */
    private final OrderLifecycleSupport orderLifecycleSupport;
    /** 预约支付后履约支撑 */
    private final AppointmentCheckoutSupport appointmentCheckoutSupport;
    /** 订单创建支撑 */
    private final OrderCreateSupport orderCreateSupport;
    /** 订单查询支撑 */
    private final OrderQuerySupport orderQuerySupport;
    /** 订单发货履约支撑 */
    private final OrderDeliverySupport orderDeliverySupport;
    /** 订单核销支撑 */
    private final OrderVerificationSupport orderVerificationSupport;
    /** 拼团订单支撑 */
    private final OrderPintuanSupport orderPintuanSupport;
    /** 订单状态流转支撑 */
    private final OrderStatusSupport orderStatusSupport;
    /** 订单支付与退款支撑 */
    private final OrderPaymentSupport orderPaymentSupport;

    @Override
    public Order getById(String id) {
        return orderMapper.selectById(id);
    }

    @Override
    public Order getOne(Wrapper<Order> queryWrapper) {
        return orderMapper.selectOne(queryWrapper);
    }

    @Override
    public List<Order> list(Wrapper<Order> queryWrapper) {
        return orderMapper.selectList(queryWrapper);
    }

    @Override
    public boolean createGiftOrder(Order order) {
        return orderMapper.insert(order) > 0;
    }

    @Override
    public boolean update(Wrapper<Order> updateWrapper) {
        return orderMapper.update(null, updateWrapper) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void intoDB(TradeDTO tradeDTO) {
        orderCreateSupport.intoDB(tradeDTO, this);
    }

    @Override
    public IPage<OrderSimpleVO> queryBuyerByParams(OrderSearchParams orderSearchParams) {
        return orderQuerySupport.queryBuyerByParams(orderSearchParams, this.orderMapper);
    }

    @Override
    public List<OrderSimpleVO> queryBuyerByPaymentNo(String payOrderNo) {
        return orderQuerySupport.queryBuyerByPaymentNo(payOrderNo, this.orderMapper);
    }

    @Override
    public IPage<OrderSimpleVO> queryManageByParams(OrderSearchParams orderSearchParams) {
        return orderQuerySupport.queryManageByParams(orderSearchParams, this.orderMapper);
    }

    @Override
    public OrderNumVO getOrderNumVO(OrderSearchParams orderSearchParams) {
        return orderQuerySupport.getOrderNumVO(orderSearchParams, this.orderMapper);
    }

    @Override
    public List<Order> queryListByParams(OrderSearchParams orderSearchParams) {
        return orderQuerySupport.queryListByParams(orderSearchParams, this.orderMapper);
    }

    @Override
    public List<Order> queryListByPromotion(String orderPromotionType, String payStatus, String parentOrderSn, String orderSn) {
        return orderQuerySupport.queryListByPromotion(orderPromotionType, payStatus, parentOrderSn, orderSn, this.orderMapper);
    }

    @Override
    public long queryCountByPromotion(String orderPromotionType, String payStatus, String parentOrderSn, String orderSn) {
        return orderQuerySupport.queryCountByPromotion(orderPromotionType, payStatus, parentOrderSn, orderSn, this.orderMapper);
    }

    @Override
    public List<Order> queryListByPromotion(String pintuanId) {
        return orderQuerySupport.queryListByPromotion(pintuanId, this.orderMapper);
    }

    @Override
    public void queryExportOrder(HttpServletResponse response, OrderSearchParams orderSearchParams) {
        orderQuerySupport.queryExportOrder(response, orderSearchParams, this.orderMapper);
    }

    @Override
    public OrderDetailVO queryDetail(String orderSn) {
        return orderQuerySupport.queryDetail(orderSn, this);
    }

    @Override
    @OrderLogPoint(description = "'订单['+#orderSn+']取消，原因为：'+#reason", orderSn = "#orderSn")
    @Transactional(rollbackFor = Exception.class)
    public Order cancel(String orderSn, String reason) {
        return orderStatusSupport.cancel(orderSn, reason, this);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void systemCancel(String orderSn, String reason, Boolean refundMoney) {
        orderLifecycleSupport.systemCancel(orderSn, reason, refundMoney);
    }

    @Override
    public Order getBySn(String orderSn) {
        return orderMapper.selectOne(new LambdaQueryWrapper<Order>().eq(Order::getSn, orderSn));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void payOrder(String orderSn, String paymentMethod, String receivableNo) {
        this.payOrder(orderSn, paymentMethod, receivableNo, null);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void payOrder(String orderSn, String paymentMethod, String receivableNo, BigDecimal price) {
        orderPaymentSupport.payOrder(orderSn, paymentMethod, receivableNo, price, this);
    }

    @Override
    public void refundDuplicatePayment(Order order, String paymentMethod, String receivableNo) {
        orderPaymentSupport.refundDuplicatePayment(order, paymentMethod, receivableNo);
    }

    @Override
    @OrderLogPoint(description = "'订单确认'", orderSn = "#orderSn")
    @Transactional(rollbackFor = Exception.class)
    public void afterOrderConfirm(String orderSn) {
        Order order = this.getBySn(orderSn);
        if (order == null) {
            return;
        }
        if (OrderPromotionTypeEnum.PINTUAN.name().equals(order.getOrderPromotionType())) {
            String parentOrderSn = CharSequenceUtil.isEmpty(order.getParentOrderSn()) ? orderSn : order.getParentOrderSn();
            if (OrderTypeEnum.E_COUPON.name().equals(order.getOrderType())
                    && CardKeyTradeSupport.isECouponFulfillmentEligible(order)) {
                eCouponFulfillmentService.reserveByOrder(orderSn);
            }
            this.checkPintuanOrder(order.getPromotionId(), parentOrderSn);
            return;
        }
        if (OrderTypeEnum.E_COUPON.name().equals(order.getOrderType())) {
            if (CardKeyTradeSupport.isECouponFulfillmentEligible(order)) {
                eCouponFulfillmentService.fulfillAfterPayment(orderSn);
            }
            return;
        }
        if (OrderTypeEnum.APPOINTMENT.name().equals(order.getOrderType())) {
            appointmentCheckoutSupport.fulfillAfterPayment(orderSn);
            return;
        }
        if (OrderTypeEnum.NORMAL.name().equals(order.getOrderType())) {
            this.normalOrderConfirm(orderSn);
        } else if (OrderTypeEnum.VIRTUAL.name().equals(order.getOrderType())) {
            this.virtualOrderConfirm(orderSn);
        }
    }

    @Override
    @SystemLogPoint(description = "修改订单", customerLog = "'订单[' + #orderSn + ']收货信息修改，修改为'+#memberAddressDTO.consigneeDetail")
    @Transactional(rollbackFor = Exception.class)
    public Order updateConsignee(String orderSn, MemberAddressDTO memberAddressDTO) {
        return orderStatusSupport.updateConsignee(orderSn, memberAddressDTO, this);
    }

    @Override
    @OrderLogPoint(description = "'订单['+#orderSn+']发货，发货单号['+#logisticsNo+']'", orderSn = "#orderSn")
    @Transactional(rollbackFor = Exception.class)
    public Order delivery(String orderSn, String logisticsNo, String logisticsId) {
        return orderDeliverySupport.delivery(orderSn, logisticsNo, logisticsId, this, this.orderMapper);
    }

    @Override
    @OrderLogPoint(description = "'订单['+#params.orderSn+']统一发货'", orderSn = "#params.orderSn")
    @Transactional(rollbackFor = Exception.class)
    public Order fulfillOrder(OrderFulfillParamsDTO params) {
        return orderDeliverySupport.fulfillOrder(params, this, this.orderMapper);
    }

    @Override
    public Order shunFengDelivery(String orderSn) {
        return orderDeliverySupport.shunFengDelivery(orderSn, this, this.orderMapper);
    }

    @Override
    public Traces getTraces(String orderSn) {
        return orderDeliverySupport.getTraces(orderSn, this);
    }

    @Override
    public Traces getMapTraces(String orderSn) {
        return orderDeliverySupport.getMapTraces(orderSn, this);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Order take(String orderSn, String verificationCode) {
        return orderVerificationSupport.take(orderSn, verificationCode, this);
    }

    @Override
    public Order take(String verificationCode) {
        return orderVerificationSupport.take(verificationCode, this);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public String confirmVerification(String code) {
        return orderVerificationSupport.confirmVerification(code, this);
    }

    @Override
    public OrderVerificationPreviewVO previewVerification(String code) {
        return orderVerificationSupport.previewVerification(code, this);
    }

    @Override
    public IPage<OrderVerificationRecordVO> verificationRecordPage(OrderVerificationRecordSearchParams params) {
        return orderVerificationSupport.verificationRecordPage(params, this.orderMapper);
    }

    @Override
    public Order getOrderByVerificationCode(String verificationCode) {
        return orderVerificationSupport.getOrderByVerificationCode(verificationCode, this);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void complete(String orderSn) {
        orderLifecycleSupport.complete(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void systemComplete(String orderSn) {
        orderLifecycleSupport.systemComplete(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean systemCompleteECoupon(String orderSn) {
        return eCouponOrderLifecycleSupport.complete(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean systemCancelECoupon(String orderSn, String reason, Boolean refundMoney) {
        return eCouponOrderLifecycleSupport.cancel(orderSn, reason, refundMoney);
    }

    /**
     * 完成指定订单实体的收尾流程
     *
     * @param order   订单实体
     * @param orderSn 订单编号
     */
    @Transactional(rollbackFor = Exception.class)
    public void complete(Order order, String orderSn) {
        orderStatusSupport.complete(order, orderSn);
    }

    @Override
    public List<Order> getByTradeSn(String tradeSn) {
        return orderQuerySupport.getByTradeSn(tradeSn, this.orderMapper);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void sendUpdateStatusMessage(OrderMessage orderMessage) {
        orderStatusSupport.sendUpdateStatusMessage(orderMessage);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void deleteOrder(String sn) {
        orderStatusSupport.deleteOrder(sn, this);
    }

    @Override
    public Boolean invoice(String sn) {
        return orderStatusSupport.invoice(sn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void agglomeratePintuanOrder(String pintuanId, String parentOrderSn) {
        orderPintuanSupport.agglomeratePintuanOrder(pintuanId, parentOrderSn, this);
    }

    @Override
    public void getBatchDeliverList(HttpServletResponse response, List<String> logisticsName) {
        orderDeliverySupport.getBatchDeliverList(response, logisticsName);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void batchDeliver(MultipartFile files) {
        orderDeliverySupport.batchDeliver(files, this, this.orderMapper);
    }

    @Override
    public BigDecimal getPaymentTotal(String orderSn) {
        return orderQuerySupport.getPaymentTotal(orderSn, this);
    }

    @Override
    public IPage<PaymentLog> queryPaymentLogs(IPage<PaymentLog> page, Wrapper<PaymentLog> queryWrapper) {
        return orderQuerySupport.queryPaymentLogs(page, queryWrapper, this.orderMapper);
    }

    @Override
    public IPage<PaymentLog> queryPaymentLogs(Order order, SearchVO searchVO, PageVO pageVO) {
        return orderQuerySupport.queryPaymentLogs(order, searchVO, pageVO, this.orderMapper);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean checkFictitiousOrder(String pintuanId, Integer requiredNum, Boolean fictitious) {
        return orderPintuanSupport.checkFictitiousOrder(pintuanId, requiredNum, fictitious, this);
    }

    @Override
    public Order updateSellerRemark(String orderSn, String sellerRemark) {
        return orderStatusSupport.updateSellerRemark(orderSn, sellerRemark, this);
    }

    @Override
    public void countLiveOrderData(@RequestBody LiveRoomVO liveRoomVO) {
        orderQuerySupport.countLiveOrderData(liveRoomVO, this);
    }

    /**
     * 执行虚拟成团逻辑
     *
     * @param entry       拼团分组条目
     * @param requiredNum 成团人数
     */
    public void fictitiousPintuan(Map.Entry<String, List<Order>> entry, Integer requiredNum) {
        orderPintuanSupport.fictitiousPintuan(entry, requiredNum, this);
    }

    /**
     * 发送订单状态变更消息
     *
     * @param order 订单实体
     */
    public void orderStatusMessage(Order order) {
        orderStatusSupport.orderStatusMessage(order, this);
    }

    /**
     * 校验拼团订单成团进度
     *
     * @param pintuanId     拼团活动ID
     * @param parentOrderSn 父级拼团订单编号
     */
    public void checkPintuanOrder(String pintuanId, String parentOrderSn) {
        orderPintuanSupport.checkPintuanOrder(pintuanId, parentOrderSn, this);
    }

    /**
     * 处理拼团成团成功后的订单状态流转
     *
     * @param orderList 拼团订单列表
     */
    @Transactional(rollbackFor = Exception.class)
    public void pintuanOrderSuccess(List<Order> orderList) {
        orderPintuanSupport.pintuanOrderSuccess(orderList, this);
    }

    /**
     * 普通实物订单支付确认
     *
     * @param orderSn 订单编号
     */
    @Transactional(rollbackFor = Exception.class)
    public void normalOrderConfirm(String orderSn) {
        orderStatusSupport.normalOrderConfirm(orderSn, this);
    }

    /**
     * 虚拟订单支付确认
     *
     * @param orderSn 订单编号
     */
    @Transactional(rollbackFor = Exception.class)
    public void virtualOrderConfirm(String orderSn) {
        orderStatusSupport.virtualOrderConfirm(orderSn, this);
    }
}
