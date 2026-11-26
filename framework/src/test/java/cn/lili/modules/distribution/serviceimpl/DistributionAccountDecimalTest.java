package cn.lili.modules.distribution.serviceimpl;

import cn.lili.modules.distribution.entity.dos.Distribution;
import cn.lili.modules.distribution.entity.dos.DistributionGoods;
import cn.lili.modules.distribution.entity.dos.DistributionGrade;
import cn.lili.modules.distribution.entity.dos.DistributionWalletLog;
import cn.lili.modules.distribution.entity.enums.DistributionWalletLogTypeEnum;
import cn.lili.modules.distribution.mapper.DistributionWalletLogMapper;
import cn.lili.modules.distribution.service.DistributionGradeService;
import cn.lili.modules.distribution.service.DistributionService;
import cn.lili.modules.distribution.support.DistributionBuyerCommissionSupport;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 分销员账户与分销商品金额高精度十进制测试
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
@ExtendWith(MockitoExtension.class)
class DistributionAccountDecimalTest {

    @Mock
    private DistributionService distributionService;

    @Mock
    private DistributionWalletLogMapper distributionWalletLogMapper;

    @Mock
    private DistributionGradeService distributionGradeService;

    @InjectMocks
    private DistributionWalletAccountServiceImpl walletAccountService;

    private DistributionBuyerCommissionSupport buyerCommissionSupport;

    @BeforeEach
    void setUp() {
        buyerCommissionSupport = new DistributionBuyerCommissionSupport(distributionGradeService);
    }

    @Test
    @DisplayName("验证分销提现申请十进制高精度冻结与流水记录")
    void testApplyWithdrawDecimalPrecision() {
        Distribution distribution = new Distribution("M100", "分销员A");
        distribution.setId("D100");
        distribution.setCanRebate(new BigDecimal("100.55"));
        distribution.setWithdrawalFrozen(new BigDecimal("0.00"));

        when(distributionService.getById("D100")).thenReturn(distribution);
        when(distributionService.updateById(distribution)).thenReturn(true);
        when(distributionWalletLogMapper.selectCount(any(Wrapper.class))).thenReturn(0L);

        BigDecimal withdrawAmount = new BigDecimal("50.25");
        walletAccountService.applyWithdraw("D100", withdrawAmount, "W_SN_001", "idemp:withdraw:1", "提现申请");

        ArgumentCaptor<DistributionWalletLog> logCaptor = ArgumentCaptor.forClass(DistributionWalletLog.class);
        verify(distributionWalletLogMapper).insert(logCaptor.capture());

        DistributionWalletLog log = logCaptor.getValue();
        assertThat(log.getChangeAmount()).isEqualByComparingTo("50.25");
        assertThat(log.getBizType()).isEqualTo(DistributionWalletLogTypeEnum.WITHDRAW_APPLY.name());
        assertThat(log.getDistributionId()).isEqualTo("D100");

        assertThat(distribution.getCanRebate()).isEqualByComparingTo("50.30");
        assertThat(distribution.getWithdrawalFrozen()).isEqualByComparingTo("50.25");
    }

    @Test
    @DisplayName("验证分销提现审核拒绝后十进制金额精确解冻回退")
    void testRejectWithdrawDecimalPrecision() {
        Distribution distribution = new Distribution("M100", "分销员A");
        distribution.setId("D100");
        distribution.setCanRebate(new BigDecimal("50.30"));
        distribution.setWithdrawalFrozen(new BigDecimal("50.25"));

        when(distributionService.getById("D100")).thenReturn(distribution);
        when(distributionService.updateById(distribution)).thenReturn(true);
        when(distributionWalletLogMapper.selectCount(any(Wrapper.class))).thenReturn(0L);

        BigDecimal rejectAmount = new BigDecimal("50.25");
        walletAccountService.rejectWithdraw("D100", rejectAmount, "W_SN_001", "idemp:reject:1", "提现拒绝");

        assertThat(distribution.getCanRebate()).isEqualByComparingTo("100.55");
        assertThat(distribution.getWithdrawalFrozen()).isEqualByComparingTo("0.00");
    }

    @Test
    @DisplayName("验证分销佣金解冻结算时转入可提现金额与累计总额")
    void testSettleCommissionDecimalPrecision() {
        Distribution distribution = new Distribution("M100", "分销员A");
        distribution.setId("D100");
        distribution.setCommissionFrozen(new BigDecimal("30.75"));
        distribution.setCanRebate(new BigDecimal("10.00"));
        distribution.setRebateTotal(new BigDecimal("50.00"));

        when(distributionService.getById("D100")).thenReturn(distribution);
        when(distributionService.updateById(distribution)).thenReturn(true);
        when(distributionWalletLogMapper.selectCount(any(Wrapper.class))).thenReturn(0L);

        BigDecimal settleAmount = new BigDecimal("20.25");
        walletAccountService.settleCommission("D100", settleAmount, "ORDER_SN_001", "idemp:settle:1", "佣金解冻入账");

        assertThat(distribution.getCommissionFrozen()).isEqualByComparingTo("10.50");
        assertThat(distribution.getCanRebate()).isEqualByComparingTo("30.25");
        assertThat(distribution.getRebateTotal()).isEqualByComparingTo("50.00");
    }

    @Test
    @DisplayName("验证分销商品高精度单价与佣金构建及修改")
    void testDistributionGoodsDecimalPrecision() {
        GoodsSku goodsSku = new GoodsSku();
        goodsSku.setId("SKU123");
        goodsSku.setGoodsId("G123");
        goodsSku.setGoodsName("测试高精度商品");
        goodsSku.setPrice(new BigDecimal("199.99"));
        goodsSku.setSpecs("{}");

        BigDecimal commission = new BigDecimal("19.99");
        DistributionGoods dg = new DistributionGoods(goodsSku, commission);

        assertThat(dg.getPrice()).isEqualByComparingTo("199.99");
        assertThat(dg.getCommission()).isEqualByComparingTo("19.99");

        dg.setCommission(new BigDecimal("25.50"));
        assertThat(dg.getCommission()).isEqualByComparingTo("25.50");
    }

    @Test
    @DisplayName("验证买家端展示佣金根据等级比例高精度计算")
    void testBuyerCommissionSupportCalculation() {
        DistributionGrade grade = new DistributionGrade();
        grade.setId("GRADE_1");
        // 商品佣金比例 10% (0.10)
        grade.setGoodsCommissionRate(new BigDecimal("0.10"));
        when(distributionGradeService.resolveGradeWithFallback("GRADE_1")).thenReturn(grade);

        BigDecimal pool = new BigDecimal("33.33");
        BigDecimal calculated = buyerCommissionSupport.applyDirectCommission(pool, "GRADE_1");

        // 33.33 * 0.10 = 3.333 -> 默认保留两位小数 3.33
        assertThat(calculated).isEqualByComparingTo("3.33");
    }
}
