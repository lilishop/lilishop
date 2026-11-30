package cn.lili.modules.wallet;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.payment.kit.PaymentTransferSupport;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.enums.WithdrawStatusEnum;
import cn.lili.modules.wallet.entity.vo.MemberWalletVO;
import cn.lili.modules.wallet.event.WalletWithdrawalMessagePublisher;
import cn.lili.modules.wallet.mapper.MemberWithdrawApplyMapper;
import cn.lili.modules.wallet.service.MemberWalletService;
import cn.lili.modules.wallet.serviceimpl.MemberWithdrawApplyServiceImpl;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.*;

/**
 * 客户提现申请服务单元测试
 * 验证提现申请金额校验、审核状态闸门与防重复打款逻辑，全部采用纯构造器注入。
 *
 * @author Bulbasaur
 * @since 2026-12-01
 */
class MemberWithdrawApplyServiceTest {

    private MemberWithdrawApplyMapper mapper;
    private MemberWalletService walletService;
    private SettingService settingService;
    private PaymentTransferSupport paymentTransfers;
    private WalletWithdrawalMessagePublisher messagePublisher;
    private MemberWithdrawApplyServiceImpl service;

    @BeforeAll
    static void initTableInfo() {
        TableInfoHelper.initTableInfo(
                new MapperBuilderAssistant(new MybatisConfiguration(), "withdraw-apply-test"),
                MemberWithdrawApply.class);
    }

    @BeforeEach
    void setUp() {
        mapper = mock(MemberWithdrawApplyMapper.class);
        walletService = mock(MemberWalletService.class);
        settingService = mock(SettingService.class);
        paymentTransfers = mock(PaymentTransferSupport.class);
        messagePublisher = mock(WalletWithdrawalMessagePublisher.class);
        service = new MemberWithdrawApplyServiceImpl(
                mapper, walletService, settingService, paymentTransfers, messagePublisher);
    }

    /** 提现申请入口在读取钱包与系统配置前先拒绝非法金额与精度。 */
    @Test
    void rejectsInvalidWithdrawalAmountsBeforeLoadingWallet() {
        for (BigDecimal amount : new BigDecimal[]{null, BigDecimal.ZERO, new BigDecimal("-0.01"), new BigDecimal("0.001"), new BigDecimal("1000000.01")}) {
            assertThatThrownBy(() -> service.applyWithdrawal(amount, "buyer", "account"))
                    .isInstanceOf(ServiceException.class);
        }
        verifyNoInteractions(mapper, walletService, settingService, messagePublisher);
    }

    /** 审核并发未命中 APPLY 状态闸门时拒绝发消息，避免重复审核驱动重复打款。 */
    @Test
    void auditRejectsWhenStatusGateFails() {
        MemberWithdrawApply apply = new MemberWithdrawApply();
        apply.setId("apply-1");
        apply.setMemberId("m-1");
        apply.setApplyMoney(new BigDecimal("10.00"));
        when(mapper.selectById("apply-1")).thenReturn(apply);
        when(walletService.getMemberWallet("m-1")).thenReturn(new MemberWalletVO(BigDecimal.ZERO, new BigDecimal("10.00")));
        when(mapper.update(isNull(), any())).thenReturn(0);

        assertThatThrownBy(() -> service.audit("apply-1", true, "ok"))
                .isInstanceOf(ServiceException.class)
                .extracting(e -> ((ServiceException) e).getResultCode())
                .isEqualTo(ResultCode.WALLET_APPLY_ERROR);
        verifyNoInteractions(messagePublisher);
    }

    /** 审核命中状态闸门后推送对应状态消息。 */
    @Test
    void auditPublishesMessageWhenStatusGateSucceeds() {
        MemberWithdrawApply apply = new MemberWithdrawApply();
        apply.setId("apply-2");
        apply.setMemberId("m-1");
        apply.setApplyMoney(new BigDecimal("10.00"));
        when(mapper.selectById("apply-2")).thenReturn(apply);
        when(walletService.getMemberWallet("m-1")).thenReturn(new MemberWalletVO(BigDecimal.ZERO, new BigDecimal("10.00")));
        when(mapper.update(isNull(), any())).thenReturn(1);

        assertThat(service.audit("apply-2", true, "approved")).isTrue();
        verify(messagePublisher).publish(apply, WithdrawStatusEnum.VIA_AUDITING.name());
    }

    /** 非 VIA_AUDITING 状态的提现申请直接跳过打款，防止 MQ 重投重复出款。 */
    @Test
    void withdrawalSkipsNonViaAuditingStatus() {
        MemberWithdrawApply apply = new MemberWithdrawApply();
        apply.setId("apply-3");
        apply.setApplyStatus(WithdrawStatusEnum.SUCCESS.name());
        when(mapper.selectById("apply-3")).thenReturn(apply);

        service.withdrawal("apply-3");

        verifyNoInteractions(settingService, paymentTransfers, messagePublisher);
        verify(mapper, never()).updateById(any(MemberWithdrawApply.class));
    }
}
