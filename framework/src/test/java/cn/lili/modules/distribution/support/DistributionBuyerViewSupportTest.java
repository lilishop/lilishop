package cn.lili.modules.distribution.support;

import cn.lili.modules.distribution.entity.dos.Distribution;
import cn.lili.modules.distribution.entity.enums.DistributionStatusEnum;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 买家 GET /distribution 清退脱敏：返回拷贝、不改原对象。
 *
 * @author Mike
 * @date 2026-09-09
 */
class DistributionBuyerViewSupportTest {

    /**
     * 验证无分销记录时买家响应转换返回空值。
     */
    @Test
    void forBuyerResponseReturnsNullWhenNoRecord() {
        assertThat(DistributionBuyerViewSupport.forBuyerResponse(null)).isNull();
    }

    /**
     * 验证已审核通过的分销记录保持原实例及数据。
     */
    @Test
    void forBuyerResponseKeepsPassInstanceUnchanged() {
        Distribution pass = activeRecord(DistributionStatusEnum.PASS);

        Distribution view = DistributionBuyerViewSupport.forBuyerResponse(pass);

        assertThat(view).isSameAs(pass);
        assertThat(view.getCanRebate()).isEqualByComparingTo("88.50");
        assertThat(view.getRebateTotal()).isEqualByComparingTo("200.00");
    }

    /**
     * 验证申请中及审核拒绝的分销记录不被脱敏。
     */
    @Test
    void forBuyerResponseKeepsApplyAndRefuseUnmasked() {
        Distribution apply = activeRecord(DistributionStatusEnum.APPLY);
        Distribution refuse = activeRecord(DistributionStatusEnum.REFUSE);

        assertThat(DistributionBuyerViewSupport.forBuyerResponse(apply)).isSameAs(apply);
        assertThat(DistributionBuyerViewSupport.forBuyerResponse(refuse)).isSameAs(refuse);
        assertThat(apply.getCanRebate()).isEqualByComparingTo("88.50");
        assertThat(refuse.getWithdrawnTotal()).isEqualByComparingTo("12.30");
    }

    /**
     * 验证退出分销时对副本脱敏且不修改原记录。
     */
    @Test
    void forBuyerResponseMasksRetreatCopyAndLeavesSourceIntact() {
        Distribution retreated = activeRecord(DistributionStatusEnum.RETREAT);

        Distribution view = DistributionBuyerViewSupport.forBuyerResponse(retreated);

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
        assertThat(retreated.getCommissionFrozen()).isEqualByComparingTo("15.00");
        assertThat(retreated.getRebateTotal()).isEqualByComparingTo("200.00");
        assertThat(retreated.getWithdrawalFrozen()).isEqualByComparingTo("3.20");
        assertThat(retreated.getWithdrawnTotal()).isEqualByComparingTo("12.30");
        assertThat(retreated.getDistributionOrderCount()).isEqualTo(9);
        assertThat(retreated.getDistributionOrderPrice()).isEqualByComparingTo("500.00");
        assertThat(retreated.getValidSalesAmount()).isEqualByComparingTo("1000.00");
        assertThat(retreated.getValidCommissionAmount()).isEqualByComparingTo("80.00");
        assertThat(retreated.getValidCustomerCount()).isEqualTo(4);
        assertThat(retreated.getInviteCount()).isEqualTo(2);
    }

    /**
     * 构造用于买家视图转换的有效分销记录。
     *
     * @param status 测试状态
     * @return 用于买家视图转换的有效分销记录
     */
    private static Distribution activeRecord(DistributionStatusEnum status) {
        Distribution distribution = new Distribution();
        distribution.setId("D1");
        distribution.setMemberId("M1");
        distribution.setMemberName("张三");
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
