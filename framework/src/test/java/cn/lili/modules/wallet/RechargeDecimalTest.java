package cn.lili.modules.wallet;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.wallet.entity.dos.Recharge;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.service.MemberWalletService;
import cn.lili.modules.wallet.serviceimpl.RechargeServiceImpl;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 充值金额精度、条件防重、入账失败传播及取消竞态保护回归，不执行真实数据库事务。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class RechargeDecimalTest {
    private final RechargeServiceImpl service = spy(new RechargeServiceImpl());
    private final MemberWalletService wallets = mock(MemberWalletService.class);
    private Recharge recharge;

    /** 初始化充值账单与模拟钱包，注册MyBatis字段元数据以核对条件更新。 */
    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "recharge-decimal"), Recharge.class);
        recharge = new Recharge("recharge", "buyer", "buyer", new BigDecimal("0.29"));
        recharge.setId("id");
        doReturn(recharge).when(service).getOne(any(Wrapper.class));
        doReturn(true).when(service).update(any(Recharge.class), any(Wrapper.class));
        when(wallets.increase(any())).thenReturn(true);
        ReflectionTestUtils.setField(service, "memberWalletService", wallets);
    }

    /** 只有赢得非PAID状态条件更新的请求可以按原充值金额入账。 */
    @Test
    void creditsExactAmountOnlyAfterWinningStatusUpdate() {
        service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.29"));
        ArgumentCaptor<MemberWalletUpdateDTO> credit = ArgumentCaptor.forClass(MemberWalletUpdateDTO.class);
        verify(wallets).increase(credit.capture());
        assertThat(credit.getValue().getMoney()).isEqualByComparingTo("0.29");
        ArgumentCaptor<Wrapper> condition = ArgumentCaptor.forClass(Wrapper.class);
        verify(service).update(any(Recharge.class), condition.capture());
        assertThat(condition.getValue().getSqlSegment()).contains("id =", "pay_status <>");
        assertThat(recharge.getPayStatus()).isEqualTo("PAID");
        service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.29"));
        verify(wallets, times(1)).increase(any());
    }

    /** 模拟并发请求未命中条件更新，不能继续增加余额。 */
    @Test
    void skipsCreditWhenAnotherPaymentAlreadyChangedStatus() {
        doReturn(false).when(service).update(any(Recharge.class), any(Wrapper.class));
        service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.29"));
        verifyNoInteractions(wallets);
    }

    /** 金额差一分在更新状态和钱包之前拒绝，沿用原两位小数核验口径。 */
    @Test
    void rejectsMismatchedAmountBeforeUpdatingStatus() {
        assertThatThrownBy(() -> service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.30")))
                .isInstanceOf(ServiceException.class);
        verify(service, never()).update(any(Recharge.class), any(Wrapper.class));
        verifyNoInteractions(wallets);
    }

    /** 钱包返回入账失败时异常向上传播，供外部Spring事务回滚充值状态与余额。 */
    @Test
    void propagatesWalletCreditFailure() {
        when(wallets.increase(any())).thenReturn(false);
        assertThatThrownBy(() -> service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.29")))
                .isInstanceOf(ServiceException.class);
    }

    /** 保留取消单迟到付款可入账，同时取消操作不得覆盖已付款或并发到账状态。 */
    @Test
    void preservesLatePaymentAndProtectsPaidStateFromCancellation() {
        recharge.setPayStatus("CANCEL");
        service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.29"));
        clearInvocations(service);
        service.rechargeOrderCancel("recharge");
        verify(service, never()).update(any(Recharge.class), any(Wrapper.class));
        recharge.setPayStatus("UNPAID");
        service.rechargeOrderCancel("recharge");
        ArgumentCaptor<Wrapper> condition = ArgumentCaptor.forClass(Wrapper.class);
        verify(service).update(any(Recharge.class), condition.capture());
        assertThat(condition.getValue().getSqlSegment()).contains("pay_status <>");
    }

    /** 充值创建在写入前拒绝非法精度，不依赖前端校验。 */
    @Test
    void rejectsInvalidRechargeAmountsBeforeCreatingBills() {
        for (BigDecimal amount : new BigDecimal[]{null, BigDecimal.ZERO, new BigDecimal("-0.01"), new BigDecimal("0.001"), new BigDecimal("1000000.01")}) {
            assertThatThrownBy(() -> service.recharge(amount)).isInstanceOf(ServiceException.class);
        }
        verify(service, never()).save(any(Recharge.class));
    }

    /** 有效充值金额归一到分，末尾零输入兼容，不经过浮点构造账单。 */
    @Test
    void createsRechargeWithExactNormalizedMoney() {
        cn.lili.common.security.AuthUser user = new cn.lili.common.security.AuthUser();
        user.setId("buyer");
        user.setUsername("buyer");
        doReturn(true).when(service).save(any(Recharge.class));
        try (var users = mockStatic(cn.lili.common.security.context.UserContext.class)) {
            users.when(cn.lili.common.security.context.UserContext::getCurrentUser).thenReturn(user);
            Recharge created = service.recharge(new BigDecimal("1.2900"));
            assertThat(created.getRechargeMoney()).isEqualTo(new BigDecimal("1.29"));
            assertThat(created.getPayStatus()).isEqualTo("UNPAID");
        }
    }
}
