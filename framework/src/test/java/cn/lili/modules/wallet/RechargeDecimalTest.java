package cn.lili.modules.wallet;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.wallet.entity.dos.Recharge;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.mapper.RechargeMapper;
import cn.lili.modules.wallet.service.MemberWalletService;
import cn.lili.modules.wallet.serviceimpl.RechargeServiceImpl;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.*;

/**
 * 充值金额精度、条件防重、入账失败传播及取消竞态保护回归，不执行真实数据库事务。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class RechargeDecimalTest {
    private RechargeMapper rechargeMapper;
    private MemberWalletService wallets;
    private RechargeServiceImpl service;
    private Recharge recharge;

    /** 通过纯构造器初始化充值服务与模拟依赖，注册MyBatis字段元数据以核对条件更新。 */
    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "recharge-decimal"), Recharge.class);
        rechargeMapper = mock(RechargeMapper.class);
        wallets = mock(MemberWalletService.class);
        service = new RechargeServiceImpl(rechargeMapper, wallets);

        recharge = new Recharge("recharge", "buyer", "buyer", new BigDecimal("0.29"));
        recharge.setId("id");
        when(rechargeMapper.selectOne(any(Wrapper.class), eq(false))).thenReturn(recharge);
        when(rechargeMapper.update(any(Recharge.class), any(Wrapper.class))).thenReturn(1);
        when(wallets.increase(any())).thenReturn(true);
    }

    /** 只有赢得非PAID状态条件更新的请求可以按原充值金额入账。 */
    @Test
    void creditsExactAmountOnlyAfterWinningStatusUpdate() {
        service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.29"));
        ArgumentCaptor<MemberWalletUpdateDTO> credit = ArgumentCaptor.forClass(MemberWalletUpdateDTO.class);
        verify(wallets).increase(credit.capture());
        assertThat(credit.getValue().getMoney()).isEqualByComparingTo("0.29");
        ArgumentCaptor<Wrapper<Recharge>> condition = ArgumentCaptor.forClass(Wrapper.class);
        verify(rechargeMapper).update(any(Recharge.class), condition.capture());
        assertThat(condition.getValue().getSqlSegment()).contains("id =", "pay_status <>");
        assertThat(recharge.getPayStatus()).isEqualTo("PAID");
        service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.29"));
        verify(wallets, times(1)).increase(any());
    }

    /** 模拟并发请求未命中条件更新，不能继续增加余额。 */
    @Test
    void skipsCreditWhenAnotherPaymentAlreadyChangedStatus() {
        when(rechargeMapper.update(any(Recharge.class), any(Wrapper.class))).thenReturn(0);
        service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.29"));
        verifyNoInteractions(wallets);
    }

    /** 金额差一分在更新状态和钱包之前拒绝，沿用原两位小数核验口径。 */
    @Test
    void rejectsMismatchedAmountBeforeUpdatingStatus() {
        assertThatThrownBy(() -> service.paySuccess("recharge", "receipt", "WECHAT", new BigDecimal("0.30")))
                .isInstanceOf(ServiceException.class);
        verify(rechargeMapper, never()).update(any(Recharge.class), any(Wrapper.class));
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
        clearInvocations(rechargeMapper);
        service.rechargeOrderCancel("recharge");
        verify(rechargeMapper, never()).update(any(Recharge.class), any(Wrapper.class));
        recharge.setPayStatus("UNPAID");
        service.rechargeOrderCancel("recharge");
        ArgumentCaptor<Wrapper<Recharge>> condition = ArgumentCaptor.forClass(Wrapper.class);
        verify(rechargeMapper).update(any(Recharge.class), condition.capture());
        assertThat(condition.getValue().getSqlSegment()).contains("pay_status <>");
    }

    /** 充值创建在写入前拒绝非法精度，不依赖前端校验。 */
    @Test
    void rejectsInvalidRechargeAmountsBeforeCreatingBills() {
        for (BigDecimal amount : new BigDecimal[]{null, BigDecimal.ZERO, new BigDecimal("-0.01"), new BigDecimal("0.001"), new BigDecimal("1000000.01")}) {
            assertThatThrownBy(() -> service.recharge(amount)).isInstanceOf(ServiceException.class);
        }
        verify(rechargeMapper, never()).insert(any(Recharge.class));
    }

    /** 有效充值金额归一到分，末尾零输入兼容，不经过浮点构造账单。 */
    @Test
    void createsRechargeWithExactNormalizedMoney() {
        cn.lili.common.security.AuthUser user = new cn.lili.common.security.AuthUser();
        user.setId("buyer");
        user.setUsername("buyer");
        when(rechargeMapper.insert(any(Recharge.class))).thenReturn(1);
        try (var users = mockStatic(cn.lili.common.security.context.UserContext.class)) {
            users.when(cn.lili.common.security.context.UserContext::getCurrentUser).thenReturn(user);
            Recharge created = service.recharge(new BigDecimal("1.2900"));
            assertThat(created.getRechargeMoney()).isEqualTo(new BigDecimal("1.29"));
            assertThat(created.getPayStatus()).isEqualTo("UNPAID");
        }
    }
}
