package cn.lili.modules.payment.kit.plugin.wallet;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.modules.payment.kit.dto.PayParam;
import cn.lili.modules.payment.kit.dto.PaymentSuccessParams;
import cn.lili.modules.payment.kit.params.dto.CashierParam;
import cn.lili.modules.payment.service.PaymentService;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.entity.enums.DepositServiceTypeEnum;
import cn.lili.modules.wallet.service.MemberWalletService;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 十进制收银金额与钱包DTO的支付及失败返还边界回归，不访问钱包数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class WalletPaymentDecimalBridgeTest {

    /** 钱包扣款和支付通知金额保持同一十进制值。 */
    @Test
    void forwardsDecimalAmountAfterWalletDebit() {
        PaymentService payments = mock(PaymentService.class);
        MemberWalletService wallets = mock(MemberWalletService.class);
        WalletPlugin plugin = plugin(payments, wallets);
        when(wallets.reduce(any())).thenReturn(true);
        AuthUser user = mock(AuthUser.class);
        when(user.getId()).thenReturn("buyer");
        try (var users = mockStatic(UserContext.class)) {
            users.when(UserContext::getCurrentUser).thenReturn(user);
            plugin.callBack(new PayParam(), cashier());
        }
        ArgumentCaptor<MemberWalletUpdateDTO> debit = ArgumentCaptor.forClass(MemberWalletUpdateDTO.class);
        verify(wallets).reduce(debit.capture());
        assertThat(debit.getValue().getMoney()).isEqualByComparingTo("0.29");
        ArgumentCaptor<PaymentSuccessParams> success = ArgumentCaptor.forClass(PaymentSuccessParams.class);
        verify(payments).success(success.capture());
        assertThat(success.getValue().getPrice()).isEqualByComparingTo("0.29");
        verify(wallets, never()).increase(any());
    }

    /** 支付服务拒绝入账时按原规则返还同额，保留异常向上传播，不吞掉失败。 */
    @Test
    void restoresSameWalletAmountWhenPaymentFails() {
        PaymentService payments = mock(PaymentService.class);
        MemberWalletService wallets = mock(MemberWalletService.class);
        WalletPlugin plugin = plugin(payments, wallets);
        when(wallets.reduce(any())).thenReturn(true);
        ServiceException failure = new ServiceException(ResultCode.PAY_INCONSISTENT_ERROR);
        doThrow(failure).when(payments).success(any());
        AuthUser user = mock(AuthUser.class);
        when(user.getId()).thenReturn("buyer");
        try (var users = mockStatic(UserContext.class)) {
            users.when(UserContext::getCurrentUser).thenReturn(user);
            assertThatThrownBy(() -> plugin.callBack(new PayParam(), cashier())).isSameAs(failure);
        }
        ArgumentCaptor<MemberWalletUpdateDTO> credit = ArgumentCaptor.forClass(MemberWalletUpdateDTO.class);
        verify(wallets).increase(credit.capture());
        assertThat(credit.getValue().getMoney()).isEqualByComparingTo("0.29");
        assertThat(credit.getValue().getServiceType()).isEqualTo(DepositServiceTypeEnum.WALLET_REFUND.name());
    }

    /**
     * 创建仅使用模拟依赖的支付插件。
     * @param payments 模拟支付服务
     * @param wallets 模拟钱包服务
     * @return 支付插件
     */
    private WalletPlugin plugin(PaymentService payments, MemberWalletService wallets) {
        WalletPlugin plugin = new WalletPlugin();
        ReflectionTestUtils.setField(plugin, "paymentService", payments);
        ReflectionTestUtils.setField(plugin, "memberWalletService", wallets);
        return plugin;
    }

    /**
     * 创建应付29分的收银参数。
     * @return 收银参数，金额单位元
     */
    private CashierParam cashier() {
        CashierParam param = new CashierParam();
        param.setOrderSns("order");
        param.setPrice(new BigDecimal("0.29"));
        return param;
    }
}
