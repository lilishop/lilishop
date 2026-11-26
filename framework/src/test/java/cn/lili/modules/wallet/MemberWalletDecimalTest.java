package cn.lili.modules.wallet;

import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.RocketmqCustomProperties;
import cn.lili.modules.wallet.entity.dos.MemberWallet;
import cn.lili.modules.wallet.entity.dos.WalletLog;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.mapper.MemberWalletMapper;
import cn.lili.modules.wallet.service.WalletLogService;
import cn.lili.modules.wallet.serviceimpl.MemberWalletServiceImpl;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import org.apache.ibatis.scripting.defaults.DefaultParameterHandler;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;
import java.sql.PreparedStatement;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.*;

/**
 * 钱包金额校验、余额不足、带符号流水及原子扣款SQL的十进制JDBC绑定回归，不连接数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class MemberWalletDecimalTest {
    private final MemberWalletServiceImpl service = spy(new MemberWalletServiceImpl());
    private final MemberWalletMapper mapper = mock(MemberWalletMapper.class);
    private final WalletLogService logs = mock(WalletLogService.class);

    /** 注入模拟钱包与日志，通知文案读取不访问真实数据库。 */
    @BeforeEach
    void setUp() {
        MemberWallet wallet = new MemberWallet();
        wallet.setMemberName("buyer");
        doReturn(wallet).when(service).getOne(any(Wrapper.class), eq(false));
        doReturn("0.29").when(service).currentBalanceStr("buyer");
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "walletLogService", logs);
        ReflectionTestUtils.setField(service, "rocketmqCustomProperties", mock(RocketmqCustomProperties.class));
        ReflectionTestUtils.setField(service, "liliMessageTemplate", mock(cn.lili.message.LiliMessageTemplate.class));
    }

    /** 五种余额或冻结变动入口均在写入前拒绝空值、零、负数及分以下金额。 */
    @Test
    void rejectsInvalidMoneyBeforeTouchingBalancesOrLogs() {
        BigDecimal[] invalid = {null, BigDecimal.ZERO, new BigDecimal("-0.01"), new BigDecimal("0.001")};
        for (BigDecimal amount : invalid) {
            assertThatThrownBy(() -> service.increase(change(amount))).isInstanceOf(ServiceException.class);
            assertThatThrownBy(() -> service.reduce(change(amount))).isInstanceOf(ServiceException.class);
            assertThatThrownBy(() -> service.reduceWithdrawal(change(amount))).isInstanceOf(ServiceException.class);
            assertThatThrownBy(() -> service.increaseWithdrawal(change(amount))).isInstanceOf(ServiceException.class);
            assertThatThrownBy(() -> service.reduceFrozen(change(amount))).isInstanceOf(ServiceException.class);
        }
        verifyNoInteractions(mapper, logs);
    }

    /** 正确传递29分并保存正负流水，额外末尾零输入归一为两位小数。 */
    @Test
    void keepsExactDebitAndCreditAmountsAndSignedLogs() {
        when(mapper.increaseWallet(any(), any())).thenReturn(1);
        when(mapper.reduceWallet(any(), any())).thenReturn(1);
        service.increase(change(new BigDecimal("0.2900")));
        service.reduce(change(new BigDecimal("0.29")));
        verify(mapper).increaseWallet("buyer", new BigDecimal("0.29"));
        verify(mapper).reduceWallet("buyer", new BigDecimal("0.29"));
        ArgumentCaptor<WalletLog> entries = ArgumentCaptor.forClass(WalletLog.class);
        verify(logs, times(2)).save(entries.capture());
        assertThat(entries.getAllValues().get(0).getMoney()).isEqualByComparingTo("0.29");
        assertThat(entries.getAllValues().get(1).getMoney()).isEqualByComparingTo("-0.29");
    }

    /** 扣款或冻结额度不足时不写流水；增加余额未命中记录也不能伪装入账成功。 */
    @Test
    void doesNotWriteLogsWhenAtomicUpdateDoesNotAffectWallet() {
        assertThat(service.reduce(change(new BigDecimal("0.29")))).isFalse();
        assertThatThrownBy(() -> service.increase(change(new BigDecimal("0.29")))).isInstanceOf(ServiceException.class);
        assertThatThrownBy(() -> service.reduceWithdrawal(change(new BigDecimal("0.29")))).isInstanceOf(ServiceException.class);
        assertThatThrownBy(() -> service.increaseWithdrawal(change(new BigDecimal("0.29")))).isInstanceOf(ServiceException.class);
        assertThatThrownBy(() -> service.reduceFrozen(change(new BigDecimal("0.29")))).isInstanceOf(ServiceException.class);
        verifyNoInteractions(logs);
    }

    /** 验证实际Mapper生成的条件SQL将扣款金额与余额条件均绑定为BigDecimal，不经过Double。 */
    @Test
    void bindsDecimalMoneyToAtomicDebitAndBalancePredicate() throws Exception {
        MybatisConfiguration config = new MybatisConfiguration();
        config.addMapper(MemberWalletMapper.class);
        var statement = config.getMappedStatement(MemberWalletMapper.class.getName() + ".reduceWallet");
        BigDecimal money = new BigDecimal("99999999.99");
        Map<String, Object> params = Map.of("money", money, "memberId", "buyer");
        var sql = statement.getBoundSql(params);
        PreparedStatement jdbc = mock(PreparedStatement.class);
        new DefaultParameterHandler(statement, params, sql).setParameters(jdbc);
        verify(jdbc).setBigDecimal(1, money);
        verify(jdbc).setString(2, "buyer");
        verify(jdbc).setBigDecimal(3, money);
        assertThat(sql.getSql()).contains("member_wallet = member_wallet - ?", "member_wallet >= ?");
    }

    /** 提现入口先校验金额精度和范围，非法输入不读取客户、钱包或配置。 */
    @Test
    void rejectsInvalidWithdrawalAmountsBeforeLoadingWallet() {
        for (BigDecimal amount : new BigDecimal[]{null, BigDecimal.ZERO, new BigDecimal("-0.01"), new BigDecimal("0.001"), new BigDecimal("1000000.01")}) {
            assertThatThrownBy(() -> service.applyWithdrawal(amount, "buyer", "account")).isInstanceOf(ServiceException.class);
        }
        verifyNoInteractions(mapper, logs);
    }

    /**
     * 创建待校验的钱包变动参数。
     * @param amount 变动金额，单位元
     * @return 钱包变动参数
     */
    private MemberWalletUpdateDTO change(BigDecimal amount) {
        return new MemberWalletUpdateDTO(amount, "buyer", "test", "WALLET_RECHARGE");
    }
}
