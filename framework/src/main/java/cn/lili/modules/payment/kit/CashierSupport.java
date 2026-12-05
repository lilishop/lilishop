package cn.lili.modules.payment.kit;

import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.common.context.ThreadContextHolder;
import cn.lili.common.enums.ClientTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.StringUtils;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.payment.entity.enums.CashierEnum;
import cn.lili.modules.payment.entity.enums.PaymentClientEnum;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.payment.kit.dto.PayParam;
import cn.lili.modules.payment.kit.dto.PaymentQueryResult;
import cn.lili.modules.payment.kit.params.CashierExecute;
import cn.lili.modules.payment.kit.params.dto.CashierParam;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.OrderSetting;
import cn.lili.modules.system.entity.dto.payment.PaymentSupportSetting;
import cn.lili.modules.system.entity.dto.payment.dto.PaymentSupportItem;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dto.TransferResultDTO;
import cn.lili.modules.wallet.service.MemberWalletService;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;
import org.springframework.util.Assert;

import java.util.List;
import java.util.Locale;

/**
 * 收银台工具
 * <p>
 * 至少注册一个收银处理器，沿用容器提供的处理器顺序匹配支付入口；
 * 支付插件通过 {@link PaymentPluginRegistry} 按渠道编码路由，支持内置及第三方 SPI 扩展支付方式。
 *
 * @author Chopper
 * @since 2020-12-19 09:25
 */
@Component
@Slf4j
public class CashierSupport {

    /** 提现打款分发组件 */
    private final PaymentTransferSupport paymentTransfers;
    /** 支付插件 SPI 注册中心 */
    private final PaymentPluginRegistry paymentPluginRegistry;
    /** 收银处理器列表 */
    private final List<CashierExecute> cashierExecuteList;
    /** 会员预存款服务 */
    private final MemberWalletService memberWalletService;
    /** 系统设置服务 */
    private final SettingService settingService;

    /**
     * 注入收银台依赖，并保留原必需集合注入的约束：没有处理器时拒绝创建组件。
     * 保留容器给出的处理器顺序，不改变各支付入口的匹配优先级。
     *
     * @param paymentTransfers      提现打款分发组件
     * @param paymentPluginRegistry 支付插件 SPI 注册中心
     * @param cashierExecuteList    收银处理器，至少包含一个处理器
     * @param memberWalletService   会员预存款服务
     * @param settingService        支付方式与订单配置服务
     * @throws IllegalArgumentException 收银处理器列表为null或为空
     */
    public CashierSupport(PaymentTransferSupport paymentTransfers,
                          PaymentPluginRegistry paymentPluginRegistry,
                          List<CashierExecute> cashierExecuteList,
                          MemberWalletService memberWalletService,
                          SettingService settingService) {
        Assert.notEmpty(cashierExecuteList, "至少需要一个收银处理器CashierExecute");
        this.paymentTransfers = paymentTransfers;
        this.paymentPluginRegistry = paymentPluginRegistry;
        this.cashierExecuteList = cashierExecuteList;
        this.memberWalletService = memberWalletService;
        this.settingService = settingService;
    }

    /**
     * 支付（内置枚举重载）。
     *
     * @param paymentMethodEnum 支付渠道枚举
     * @param paymentClientEnum 支付方式枚举
     * @param request           HTTP 请求
     * @param response          HTTP 响应
     * @param payParam          支付参数
     * @return 支付消息
     */
    public ResultMessage<Object> payment(PaymentMethodEnum paymentMethodEnum, PaymentClientEnum paymentClientEnum,
                                         HttpServletRequest request, HttpServletResponse response,
                                         PayParam payParam) {
        if (paymentMethodEnum == null) {
            throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
        }
        return payment(paymentMethodEnum.name(), paymentClientEnum, request, response, payParam);
    }

    /**
     * 支付（SPI 渠道编码重载，支持第三方扩展支付渠道并校验客户端后台开关）。
     *
     * @param paymentMethod     支付渠道编码（如 WECHAT、ALIPAY、STRIPE）
     * @param paymentClientEnum 支付调起方式枚举
     * @param request           HTTP 请求
     * @param response          HTTP 响应
     * @param payParam          支付参数
     * @return 支付消息
     */
    public ResultMessage<Object> payment(String paymentMethod, PaymentClientEnum paymentClientEnum,
                                         HttpServletRequest request, HttpServletResponse response,
                                         PayParam payParam) {
        if (paymentClientEnum == null || CharSequenceUtil.isBlank(paymentMethod) || payParam == null) {
            throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
        }

        String normalizedMethod = paymentMethod.trim().toUpperCase(Locale.ROOT);

        // 校验当前客户端是否开启该支付方式
        List<String> supports = support(payParam.getClientType());
        if (CashierEnum.PAID_MEMBER.name().equals(payParam.getOrderType())) {
            supports = supports.stream()
                    .filter(method -> java.util.List.of("WECHAT", "ALIPAY", "WALLET").contains(method)).toList();
        }
        if (supports == null || !supports.contains(normalizedMethod)) {
            log.warn("支付请求被拒绝：客户端[{}]未开启支付方式[{}]，orderType={}, sn={}",
                    payParam.getClientType(), normalizedMethod, payParam.getOrderType(), payParam.getSn());
            throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
        }

        // 从 SPI 注册中心获取支付插件
        Payment payment = paymentPluginRegistry.require(normalizedMethod);
        log.info("支付请求：客户端：{},支付类型：{},请求：{}", paymentClientEnum.name(), normalizedMethod, payParam.toString());

        // 支付方式调用
        switch (paymentClientEnum) {
            case H5:
                return payment.h5pay(request, response, payParam);
            case APP:
                return payment.appPay(request, payParam);
            case JSAPI:
                return payment.jsApiPay(request, payParam);
            case NATIVE:
                return payment.nativePay(request, payParam);
            case MP:
                return payment.mpPay(request, payParam);
            default:
                return null;
        }
    }

    /**
     * 支付 支持的支付方式
     *
     * @param client 客户端类型
     * @return 支持的支付方式
     */
    public List<String> support(String client) {
        ClientTypeEnum clientTypeEnum;
        try {
            clientTypeEnum = ClientTypeEnum.valueOf(client);
        } catch (IllegalArgumentException e) {
            throw new ServiceException(ResultCode.PAY_CLIENT_TYPE_ERROR);
        }
        Setting setting = settingService.get(SettingEnum.PAYMENT_SUPPORT.name());
        PaymentSupportSetting paymentSupportSetting = JSONUtil.toBean(setting.getSettingValue(), PaymentSupportSetting.class);
        for (PaymentSupportItem paymentSupportItem : paymentSupportSetting.getPaymentSupportItems()) {
            if (paymentSupportItem.getClient().equals(clientTypeEnum.name())) {
                return paymentSupportItem.getSupports();
            }
        }
        throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
    }

    /**
     * 支付回调（内置枚举重载）。
     *
     * @param paymentMethodEnum 支付渠道枚举
     * @param request           HTTP 请求
     */
    public void callback(PaymentMethodEnum paymentMethodEnum, HttpServletRequest request) {
        if (paymentMethodEnum == null) {
            throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
        }
        callback(paymentMethodEnum.name(), request);
    }

    /**
     * 支付回调（SPI 渠道编码重载）。
     *
     * @param paymentMethod 支付渠道编码
     * @param request       HTTP 请求
     */
    public void callback(String paymentMethod, HttpServletRequest request) {
        log.info("支付回调：支付类型：{}", paymentMethod);
        Payment payment = paymentPluginRegistry.require(paymentMethod);
        payment.callBack(request);
    }

    /**
     * 支付异步通知（内置枚举重载）。
     *
     * @param paymentMethodEnum 支付渠道
     * @param request           HTTP 请求
     */
    public void notify(PaymentMethodEnum paymentMethodEnum, HttpServletRequest request) {
        notify(paymentMethodEnum, request, ThreadContextHolder.getHttpResponse());
    }

    /**
     * 支付异步通知（SPI 渠道编码重载）。
     *
     * @param paymentMethod 支付渠道编码
     * @param request       HTTP 请求
     */
    public void notify(String paymentMethod, HttpServletRequest request) {
        notify(paymentMethod, request, ThreadContextHolder.getHttpResponse());
    }

    /**
     * 支付通知（内置枚举重载，带响应对象）。
     *
     * @param paymentMethodEnum 支付渠道
     * @param request           请求
     * @param response          响应
     */
    public void notify(PaymentMethodEnum paymentMethodEnum,
                       HttpServletRequest request,
                       HttpServletResponse response) {
        if (paymentMethodEnum == null) {
            throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
        }
        notify(paymentMethodEnum.name(), request, response);
    }

    /**
     * 支付通知（SPI 渠道编码重载，带响应对象）。
     *
     * @param paymentMethod 支付渠道编码
     * @param request       请求
     * @param response      响应
     */
    public void notify(String paymentMethod,
                       HttpServletRequest request,
                       HttpServletResponse response) {
        log.info("支付异步通知：支付类型：{}", paymentMethod);
        Payment payment = paymentPluginRegistry.require(paymentMethod);
        payment.notify(request, response);
    }

    /**
     * 主动查询支付渠道支付结果（内置枚举重载）。
     *
     * @param paymentMethodEnum 支付渠道
     * @param outTradeNo        外部商户单号
     * @return 查单结果
     */
    public PaymentQueryResult query(PaymentMethodEnum paymentMethodEnum, String outTradeNo) {
        if (paymentMethodEnum == null) {
            return PaymentQueryResult.builder().exists(false).isPaid(false).isClosed(false).build();
        }
        return query(paymentMethodEnum.name(), outTradeNo);
    }

    /**
     * 主动查询支付渠道支付结果（SPI 渠道编码重载）。
     *
     * @param paymentMethod 支付渠道编码
     * @param outTradeNo    外部商户单号
     * @return 查单结果
     */
    public PaymentQueryResult query(String paymentMethod, String outTradeNo) {
        if (CharSequenceUtil.isBlank(paymentMethod) || StringUtils.isEmpty(outTradeNo)) {
            return PaymentQueryResult.builder().exists(false).isPaid(false).isClosed(false).build();
        }
        Payment payment = paymentPluginRegistry.require(paymentMethod);
        return payment.query(outTradeNo);
    }

    /**
     * 关闭渠道订单（内置枚举重载）。
     *
     * @param paymentMethodEnum 支付渠道
     * @param outTradeNo        外部商户单号
     */
    public void close(PaymentMethodEnum paymentMethodEnum, String outTradeNo) {
        if (paymentMethodEnum == null) {
            return;
        }
        close(paymentMethodEnum.name(), outTradeNo);
    }

    /**
     * 关闭渠道订单（SPI 渠道编码重载）。
     *
     * @param paymentMethod 支付渠道编码
     * @param outTradeNo    外部商户单号
     */
    public void close(String paymentMethod, String outTradeNo) {
        if (CharSequenceUtil.isBlank(paymentMethod) || StringUtils.isEmpty(outTradeNo)) {
            return;
        }
        Payment payment = paymentPluginRegistry.require(paymentMethod);
        payment.close(outTradeNo);
    }

    /**
     * 转账异步通知（内置枚举重载）。
     *
     * @param paymentMethodEnum 支付渠道
     * @param request           HTTP 请求
     */
    public void transferNotify(PaymentMethodEnum paymentMethodEnum, HttpServletRequest request) {
        if (paymentMethodEnum == null) {
            throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
        }
        transferNotify(paymentMethodEnum.name(), request);
    }

    /**
     * 转账异步通知（SPI 渠道编码重载）。
     *
     * @param paymentMethod 支付渠道编码
     * @param request       HTTP 请求
     */
    public void transferNotify(String paymentMethod, HttpServletRequest request) {
        log.info("转账异步通知：支付类型：{}", paymentMethod);
        Payment payment = paymentPluginRegistry.require(paymentMethod);
        payment.transferNotify(request);
    }

    /**
     * 用户提现（内置枚举重载）。
     *
     * @param paymentMethodEnum   支付渠道
     * @param memberWithdrawApply 用户提现申请
     * @return 打款结果
     */
    public TransferResultDTO transfer(PaymentMethodEnum paymentMethodEnum, MemberWithdrawApply memberWithdrawApply) {
        return paymentTransfers.transfer(paymentMethodEnum, memberWithdrawApply);
    }

    /**
     * 用户提现（SPI 渠道编码重载）。
     *
     * @param paymentMethod       支付渠道编码
     * @param memberWithdrawApply 用户提现申请
     * @return 打款结果
     */
    public TransferResultDTO transfer(String paymentMethod, MemberWithdrawApply memberWithdrawApply) {
        return paymentTransfers.transfer(paymentMethod, memberWithdrawApply);
    }

    /**
     * 获取收银台参数
     *
     * @param payParam 支付请求参数
     * @return 收银台参数
     */
    public CashierParam cashierParam(PayParam payParam) {
        for (CashierExecute paramInterface : cashierExecuteList) {
            CashierParam cashierParam = paramInterface.getPaymentParams(payParam);
            if (cashierParam == null) {
                continue;
            }
            if (cashierParam.getPrice().signum() <= 0) {
                throw new ServiceException(ResultCode.PAY_UN_WANTED);
            }
            cashierParam.setSupport(support(payParam.getClientType()));
            if (CashierEnum.PAID_MEMBER.name().equals(payParam.getOrderType())) {
                cashierParam.setSupport(cashierParam.getSupport().stream()
                        .filter(method -> java.util.List.of("WECHAT", "ALIPAY", "WALLET").contains(method)).toList());
            }
            cashierParam.setWalletValue(memberWalletService.getMemberWallet(UserContext.getCurrentUser().getId()).getMemberWallet());
            OrderSetting orderSetting = JSONUtil.toBean(settingService.get(SettingEnum.ORDER_SETTING.name()).getSettingValue(), OrderSetting.class);
            Integer minute = orderSetting.getAutoCancel();
            if (cashierParam.getAutoCancel() == null) {
                cashierParam.setAutoCancel(cashierParam.getCreateTime().getTime() + minute * 1000 * 60);
            }
            return cashierParam;
        }
        log.error("错误的支付请求:{}", payParam.toString());
        throw new ServiceException(ResultCode.PAY_CASHIER_ERROR);
    }

    /**
     * 支付结果
     *
     * @param payParam 支付参数
     * @return 是否已支付
     */
    public Boolean paymentResult(PayParam payParam) {
        for (CashierExecute cashierExecute : cashierExecuteList) {
            if (cashierExecute.cashierEnum().name().equals(payParam.getOrderType())) {
                return cashierExecute.paymentResult(payParam);
            }
        }
        return false;
    }
}
