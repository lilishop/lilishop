package cn.lili.modules.payment.kit;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.payment.kit.dto.PayParam;
import cn.lili.modules.payment.kit.dto.PaymentQueryResult;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dto.TransferResultDTO;

import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

/**
 * 支付接口
 *
 * @author Chopper
 * @since 2020-12-21 09:32
 */
public interface Payment {

    /**
     * 返回当前支付插件的唯一渠道编码（不区分大小写，如 WECHAT、ALIPAY、STRIPE、PAYPAL）。
     * <p>
     * 第三方支付插件只需覆写本方法并注册为 Spring Bean，即可被 {@link PaymentPluginRegistry} 自动发现，
     * 无需修改 {@link PaymentMethodEnum}。内置插件默认返回 {@code null}，由注册中心按既有 Bean 名自动映射。
     *
     * @return 支付渠道编码，默认 {@code null}
     */
    default String paymentCode() {
        return null;
    }

    /**
     * 返回支付渠道展示名称（供扩展插件声明显示名，默认回退至 {@link #paymentCode()}）。
     *
     * @return 展示名称
     */
    default String paymentDisplayName() {
        return paymentCode();
    }

    /**
     * 普通移动网页调用支付app
     *
     * @param request  HttpServletRequest
     * @param response HttpServletResponse
     * @param payParam api参数
     * @return 移动支付所需参数
     */
    default ResultMessage<Object> h5pay(HttpServletRequest request, HttpServletResponse response, PayParam payParam) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 公众号内部调用支付
     *
     * @param request  HttpServletRequest
     * @param payParam api参数
     * @return 公众号内部支付参数
     */
    default ResultMessage<Object> jsApiPay(HttpServletRequest request, PayParam payParam) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * app支付
     *
     * @param request  HttpServletRequest
     * @param payParam 支付参数
     * @return app支付所需参数
     */
    default ResultMessage<Object> appPay(HttpServletRequest request, PayParam payParam) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 展示二维码扫描支付
     *
     * @param request  HttpServletRequest
     * @param payParam 支付参数
     * @return 二维码内容
     */
    default ResultMessage<Object> nativePay(HttpServletRequest request, PayParam payParam) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 小程序支付
     *
     * @param request  HttpServletRequest
     * @param payParam 支付参数
     * @return 二维码内容
     */
    default ResultMessage<Object> mpPay(HttpServletRequest request, PayParam payParam) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }


    /**
     * 退款
     *
     * @param refundLog 退款请求参数
     */
    default void refund(RefundLog refundLog) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 回调
     *
     * @param request HttpServletRequest
     */
    default void callBack(HttpServletRequest request) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 异步通知（带响应对象）
     *
     * @param request  HttpServletRequest
     * @param response HttpServletResponse
     */
    default void notify(HttpServletRequest request, HttpServletResponse response) {
        notify(request);
    }

    /**
     * 主动查询支付渠道订单状态
     *
     * @param outTradeNo 外部商户单号（对应 Order.payOrderNo）
     * @return 查单结果
     */
    default PaymentQueryResult query(String outTradeNo) {
        throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
    }

    /**
     * 关闭支付渠道未支付订单
     *
     * @param outTradeNo 外部商户单号（对应 Order.payOrderNo）
     */
    default void close(String outTradeNo) {
        // 默认空实现
    }

    /**
     * 异步通知
     *
     * @param request HttpServletRequest
     */
    default void notify(HttpServletRequest request) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 转账 异步通知
     *
     * @param request HttpServletRequest
     */
    default void transferNotify(HttpServletRequest request) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 退款异步通知
     *
     * @param request HttpServletRequest
     */
    default void refundNotify(HttpServletRequest request) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 提现
     */
    default TransferResultDTO transfer(MemberWithdrawApply memberWithdrawApply) {
        throw new ServiceException(ResultCode.PAY_ERROR);
    }

    /**
     * 支付回调地址（内置枚举重载）
     *
     * @param api               api地址
     * @param paymentMethodEnum 支付类型
     * @return 回调地址
     */
    default String callbackUrl(String api, PaymentMethodEnum paymentMethodEnum) {
        return callbackUrl(api, paymentMethodEnum.name());
    }

    /**
     * 支付回调地址（SPI 字符串编码重载，供第三方支付插件复用）
     *
     * @param api           api地址
     * @param paymentMethod 支付渠道编码
     * @return 回调地址
     */
    default String callbackUrl(String api, String paymentMethod) {
        return api + "/buyer/payment/cashier/callback/" + paymentMethod;
    }

    /**
     * 支付异步通知地址（内置枚举重载）
     *
     * @param api               api地址
     * @param paymentMethodEnum 支付类型
     * @return 异步通知地址
     */
    default String notifyUrl(String api, PaymentMethodEnum paymentMethodEnum) {
        return notifyUrl(api, paymentMethodEnum.name());
    }

    /**
     * 支付异步通知地址（SPI 字符串编码重载）
     *
     * @param api           api地址
     * @param paymentMethod 支付渠道编码
     * @return 异步通知地址
     */
    default String notifyUrl(String api, String paymentMethod) {
        return api + "/buyer/payment/cashier/notify/" + paymentMethod;
    }

    /**
     * 退款支付异步通知地址（内置枚举重载）
     *
     * @param api               api地址
     * @param paymentMethodEnum 支付类型
     * @return 退款异步通知地址
     */
    default String refundNotifyUrl(String api, PaymentMethodEnum paymentMethodEnum) {
        return refundNotifyUrl(api, paymentMethodEnum.name());
    }

    /**
     * 退款支付异步通知地址（SPI 字符串编码重载）
     *
     * @param api           api地址
     * @param paymentMethod 支付渠道编码
     * @return 退款异步通知地址
     */
    default String refundNotifyUrl(String api, String paymentMethod) {
        return api + "/buyer/payment/cashierRefund/notify/" + paymentMethod;
    }

    /**
     * 转账异步通知地址（内置枚举重载）
     *
     * @param api               api地址
     * @param paymentMethodEnum 支付类型
     * @return 转账异步通知地址
     */
    default String transferNotifyUrl(String api, PaymentMethodEnum paymentMethodEnum) {
        return transferNotifyUrl(api, paymentMethodEnum.name());
    }

    /**
     * 转账异步通知地址（SPI 字符串编码重载）
     *
     * @param api           api地址
     * @param paymentMethod 支付渠道编码
     * @return 转账异步通知地址
     */
    default String transferNotifyUrl(String api, String paymentMethod) {
        return api + "/buyer/payment/cashier/transfer/notify/" + paymentMethod;
    }
}
