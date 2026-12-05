package cn.lili.modules.payment.kit;

import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dto.TransferResultDTO;
import org.springframework.stereotype.Component;

/**
 * 提现打款插件分发，供钱包与收银台共用，避免钱包依赖包含充值入口的完整收银台。
 * 通过 {@link PaymentPluginRegistry} 按渠道编码路由，支持内置与第三方 SPI 支付插件，
 * 不初始化收银入口，不增加重试、状态转换或金额处理。
 *
 * @author Bulbasaur
 * @since 2026-11-13
 */
@Component
public class PaymentTransferSupport {

    /** 支付插件 SPI 注册中心 */
    private final PaymentPluginRegistry paymentPluginRegistry;

    /**
     * 构造提现打款插件分发组件。
     *
     * @param paymentPluginRegistry 支付插件 SPI 注册中心
     */
    public PaymentTransferSupport(PaymentPluginRegistry paymentPluginRegistry) {
        this.paymentPluginRegistry = paymentPluginRegistry;
    }

    /**
     * 按内置支付方式枚举路由支付插件打款。
     *
     * @param paymentMethodEnum   原业务入口选定的支付渠道
     * @param memberWithdrawApply 已经原状态闸门校验的提现申请
     * @return 支付插件的打款结果
     */
    public TransferResultDTO transfer(PaymentMethodEnum paymentMethodEnum, MemberWithdrawApply memberWithdrawApply) {
        Payment payment = paymentPluginRegistry.require(paymentMethodEnum);
        return payment.transfer(memberWithdrawApply);
    }

    /**
     * 按支付渠道编码路由支付插件打款（支持第三方 SPI 支付插件）。
     *
     * @param paymentMethod       支付渠道编码
     * @param memberWithdrawApply 已经原状态闸门校验的提现申请
     * @return 支付插件的打款结果
     */
    public TransferResultDTO transfer(String paymentMethod, MemberWithdrawApply memberWithdrawApply) {
        Payment payment = paymentPluginRegistry.require(paymentMethod);
        return payment.transfer(memberWithdrawApply);
    }
}
