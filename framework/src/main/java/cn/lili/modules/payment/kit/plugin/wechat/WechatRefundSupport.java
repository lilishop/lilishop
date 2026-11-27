package cn.lili.modules.payment.kit.plugin.wechat;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.payment.kit.core.kit.HttpKit;
import cn.lili.modules.payment.service.RefundLogService;
import cn.lili.modules.system.entity.dto.payment.WechatPaymentSetting;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.wechat.pay.java.core.Config;
import com.wechat.pay.java.core.notification.NotificationConfig;
import com.wechat.pay.java.core.notification.NotificationParser;
import com.wechat.pay.java.core.notification.RequestParam;
import com.wechat.pay.java.service.refund.RefundService;
import com.wechat.pay.java.service.refund.model.AmountReq;
import com.wechat.pay.java.service.refund.model.CreateRequest;
import com.wechat.pay.java.service.refund.model.Refund;
import com.wechat.pay.java.service.refund.model.RefundNotification;
import com.wechat.pay.java.service.refund.model.Status;
import lombok.extern.slf4j.Slf4j;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;
import org.springframework.util.StringUtils;

import jakarta.servlet.http.HttpServletRequest;

/**
 * 微信支付退款支持组件
 * 负责微信支付退款申请、退款金额转换、渠道退款状态判定与退款日志（RefundLog）持久化，以及退款异步回调通知验签和状态推进。
 *
 * @author Bulbasaur
 * @since 2026-11-12
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class WechatRefundSupport {

    private final RefundLogService refundLogService;

    private final OrderService orderService;

    private final WechatConfigSupport wechatConfigSupport;

    /**
     * 发起微信退款申请
     * 将退款金额转换为分（单位：分），组装退款单号与异步通知地址，调用微信 V3 退款接口；若渠道返回关闭或异常状态则阻断并记录异常。
     * 沿用退款金额HALF_UP到分的规则，使用精确long转换，溢出时阻断而不发送错误金额。
     *
     * @param refundLog   退款日志实体
     * @param notifyUrl   退款异步通知 URL
     * @throws ServiceException 退款申请失败或渠道异常时抛出
     */
    public void refund(RefundLog refundLog, String notifyUrl) {
        try {
            AmountReq amount = new AmountReq();
            amount.setRefund(CurrencyUtil.toFenExact(refundLog.getTotalAmount().setScale(2, java.math.RoundingMode.HALF_UP)));
            Long payTotal = refundLog.getPayPrice() != null && refundLog.getPayPrice().signum() > 0
                    ? CurrencyUtil.toFenExact(refundLog.getPayPrice().setScale(2, java.math.RoundingMode.HALF_UP))
                    : CurrencyUtil.toFenExact(orderService.getPaymentTotal(refundLog.getOrderSn()).setScale(2, java.math.RoundingMode.HALF_UP));
            amount.setTotal(payTotal);
            amount.setCurrency("CNY");

            WechatPaymentSetting setting = wechatConfigSupport.getPaymentSetting();
            Config config = wechatConfigSupport.getWechatConfig(setting);
            RefundService refundService = new RefundService.Builder().config(config).build();

            CreateRequest request = new CreateRequest();
            request.setTransactionId(refundLog.getPaymentReceivableNo());
            request.setAmount(amount);
            request.setOutRefundNo(refundLog.getOutOrderNo());
            request.setReason(refundLog.getRefundReason());
            request.setNotifyUrl(notifyUrl);

            Refund refund = refundService.create(request);
            log.info("微信退款响应 outRefundNo={}, result={}", refundLog.getOutOrderNo(), refund);

            if (refund != null) {
                if (Status.CLOSED.equals(refund.getStatus()) || Status.ABNORMAL.equals(refund.getStatus())) {
                    refundLog.setErrorMessage("微信退款状态异常: " + refund.getStatus());
                    refundLogService.save(refundLog);
                    throw new ServiceException(ResultCode.PAY_ERROR, "微信退款失败: " + refund.getStatus());
                }
                refundLog.setReceivableNo(refund.getRefundId());
                if (Status.SUCCESS.equals(refund.getStatus())) {
                    refundLog.setIsRefund(true);
                }
            }
            refundLogService.save(refundLog);
        } catch (com.wechat.pay.java.core.exception.ServiceException e) {
            log.error("微信退款申请接口异常，orderSn={}, errorCode={}, errorMessage={}",
                    refundLog.getOrderSn(), e.getErrorCode(), e.getErrorMessage(), e);
            throw new ServiceException(ResultCode.PAY_ERROR, "微信退款申请失败: " + e.getErrorMessage());
        } catch (ServiceException e) {
            throw e;
        } catch (Exception e) {
            log.error("微信退款申请失败，orderSn={}", refundLog.getOrderSn(), e);
            throw new ServiceException(ResultCode.PAY_ERROR, "微信退款申请失败: " + (e.getMessage() != null ? e.getMessage() : "渠道异常"));
        }
    }

    /**
     * 处理微信退款异步通知
     * 校验微信支付签名、按微信 V3 通知模型 {@link RefundNotification} 解密退款通知报文（通知字段为 refund_status，非同步响应的 status），
     * 并幂等推进退款日志状态。
     *
     * @param request 包含微信退款通知请求头的 HTTP 请求
     */
    public void refundNotify(HttpServletRequest request) {
        RequestParam requestParam = new RequestParam.Builder()
                .serialNumber(request.getHeader("Wechatpay-Serial"))
                .nonce(request.getHeader("Wechatpay-Nonce"))
                .signature(request.getHeader("Wechatpay-Signature"))
                .timestamp(request.getHeader("Wechatpay-Timestamp"))
                .body(HttpKit.readData(request))
                .build();

        NotificationConfig config = wechatConfigSupport.getNotificationConfig();
        NotificationParser parser = new NotificationParser(config);

        try {
            RefundNotification notification = parser.parse(requestParam, RefundNotification.class);
            applyRefundNotification(notification);
        } catch (Exception e) {
            log.error("微信退款异步通知处理失败", e);
        }
    }

    /**
     * 将微信退款异步通知状态应用到退款日志。
     * 优先按商户退款单号（outOrderNo）精准匹配，其次按微信退款单号（receivableNo），最后兼容按原支付流水号匹配，
     * 避免同笔订单多笔部分退款时按 transactionId 查出多条；已成功的退款日志不再被乱序或重复的非成功通知回退。
     *
     * @param notification 微信 V3 退款异步通知对象
     */
    void applyRefundNotification(RefundNotification notification) {
        if (notification == null) {
            return;
        }
        RefundLog refundLog = findRefundLog(notification);
        if (refundLog == null) {
            log.warn("微信退款异步通知未匹配到退款日志，outRefundNo={}, refundId={}, transactionId={}",
                    notification.getOutRefundNo(), notification.getRefundId(), notification.getTransactionId());
            return;
        }
        if (Boolean.TRUE.equals(refundLog.getIsRefund())) {
            return;
        }
        Status refundStatus = notification.getRefundStatus();
        if (Status.SUCCESS.equals(refundStatus)) {
            refundLog.setIsRefund(true);
            if (StringUtils.hasText(notification.getRefundId())) {
                refundLog.setReceivableNo(notification.getRefundId());
            }
            refundLog.setErrorMessage(null);
        } else {
            refundLog.setIsRefund(false);
            refundLog.setErrorMessage("微信退款异步通知非成功状态: " + refundStatus);
        }
        refundLogService.saveOrUpdate(refundLog);
    }

    /**
     * 按 outRefundNo -> refundId -> transactionId 顺序查找对应的退款日志。
     *
     * @param notification 微信 V3 退款异步通知对象
     * @return 匹配到的退款日志，未找到返回 null
     */
    private RefundLog findRefundLog(RefundNotification notification) {
        if (StringUtils.hasText(notification.getOutRefundNo())) {
            RefundLog byOutRefundNo = refundLogService.getOne(new LambdaQueryWrapper<RefundLog>()
                    .eq(RefundLog::getOutOrderNo, notification.getOutRefundNo())
                    .last("LIMIT 1"));
            if (byOutRefundNo != null) {
                return byOutRefundNo;
            }
        }
        if (StringUtils.hasText(notification.getRefundId())) {
            RefundLog byRefundId = refundLogService.getOne(new LambdaQueryWrapper<RefundLog>()
                    .eq(RefundLog::getReceivableNo, notification.getRefundId())
                    .last("LIMIT 1"));
            if (byRefundId != null) {
                return byRefundId;
            }
        }
        if (StringUtils.hasText(notification.getTransactionId())) {
            return refundLogService.getOne(new LambdaQueryWrapper<RefundLog>()
                    .eq(RefundLog::getPaymentReceivableNo, notification.getTransactionId())
                    .last("LIMIT 1"));
        }
        return null;
    }
}
