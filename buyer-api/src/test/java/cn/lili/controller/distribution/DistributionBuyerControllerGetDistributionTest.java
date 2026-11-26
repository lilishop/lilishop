package cn.lili.controller.distribution;

import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.distribution.entity.dos.Distribution;
import cn.lili.modules.distribution.entity.enums.DistributionStatusEnum;
import cn.lili.modules.distribution.service.DistributionService;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * GET /distribution 清退透出脱敏对象，且不写库。
 *
 * @author Mike
 * @date 2026-09-09
 */
@ExtendWith(MockitoExtension.class)
class DistributionBuyerControllerGetDistributionTest {

    @InjectMocks
    private DistributionBuyerController controller;

    @Mock
    private DistributionService distributionService;

    /**
     * 验证会员没有分销记录时返回空结果。
     */
    @Test
    void getDistributionReturnsNullWhenNoRecord() {
        when(distributionService.getDistribution()).thenReturn(null);

        ResultMessage<Distribution> message = controller.getDistribution();

        verify(distributionService).checkDistributionSetting();
        verify(distributionService, never()).updateById(any(Distribution.class));
        assertThat(message.getResult()).isNull();
    }

    /**
     * 验证已通过审核的分销记录按原信息返回。
     */
    @Test
    void getDistributionReturnsPassRecordUnmasked() {
        Distribution pass = retreatedLikeRecord(DistributionStatusEnum.PASS);
        when(distributionService.getDistribution()).thenReturn(pass);

        ResultMessage<Distribution> message = controller.getDistribution();

        verify(distributionService, never()).updateById(any(Distribution.class));
        assertThat(message.getResult()).isSameAs(pass);
        assertThat(message.getResult().getCanRebate()).isEqualByComparingTo("88.50");
    }

    /**
     * 验证退出分销的响应信息经过脱敏且不回写原记录。
     */
    @Test
    void getDistributionReturnsMaskedRetreatObjectWithoutPersisting() {
        Distribution retreated = retreatedLikeRecord(DistributionStatusEnum.RETREAT);
        when(distributionService.getDistribution()).thenReturn(retreated);

        ResultMessage<Distribution> message = controller.getDistribution();

        verify(distributionService).checkDistributionSetting();
        verify(distributionService, never()).isRetreated(any());
        verify(distributionService, never()).updateById(any(Distribution.class));

        Distribution view = message.getResult();
        assertThat(view).isNotNull();
        assertThat(view).isNotSameAs(retreated);
        assertThat(view.getId()).isEqualTo("D1");
        assertThat(view.getMemberId()).isEqualTo("M1");
        assertThat(view.getDistributionStatus()).isEqualTo(DistributionStatusEnum.RETREAT.name());
        assertThat(view.getCanRebate()).isEqualByComparingTo(BigDecimal.ZERO);
        assertThat(view.getCommissionFrozen()).isEqualByComparingTo(BigDecimal.ZERO);
        assertThat(view.getRebateTotal()).isEqualByComparingTo(BigDecimal.ZERO);
        assertThat(view.getWithdrawalFrozen()).isEqualByComparingTo(BigDecimal.ZERO);
        assertThat(view.getWithdrawnTotal()).isEqualByComparingTo(BigDecimal.ZERO);
        assertThat(view.getDistributionOrderCount()).isZero();
        assertThat(view.getDistributionOrderPrice()).isEqualByComparingTo(BigDecimal.ZERO);
        assertThat(view.getValidSalesAmount()).isEqualByComparingTo(BigDecimal.ZERO);
        assertThat(view.getValidCommissionAmount()).isEqualByComparingTo(BigDecimal.ZERO);
        assertThat(view.getValidCustomerCount()).isZero();
        assertThat(view.getInviteCount()).isZero();
        assertThat(retreated.getCanRebate()).isEqualByComparingTo("88.50");
    }

    /**
     * 构造指定状态的退出分销测试记录。
     *
     * @param status 测试状态
     * @return 指定状态的退出分销测试记录
     */
    private static Distribution retreatedLikeRecord(DistributionStatusEnum status) {
        Distribution distribution = new Distribution();
        distribution.setId("D1");
        distribution.setMemberId("M1");
        distribution.setDistributionStatus(status.name());
        distribution.setCanRebate(new BigDecimal("88.50"));
        distribution.setCommissionFrozen(new BigDecimal("15.00"));
        distribution.setRebateTotal(new BigDecimal("200.00"));
        distribution.setWithdrawalFrozen(new BigDecimal("3.20"));
        distribution.setWithdrawnTotal(new BigDecimal("12.30"));
        distribution.setDistributionOrderCount(9);
        distribution.setDistributionOrderPrice(new BigDecimal("500.00"));
        distribution.setValidSalesAmount(new BigDecimal("1000.00"));
        distribution.setValidCommissionAmount(new BigDecimal("80.00"));
        distribution.setValidCustomerCount(4);
        distribution.setInviteCount(2);
        return distribution;
    }
}
