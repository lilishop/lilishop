package cn.lili.modules.distribution;

import cn.lili.modules.distribution.entity.dos.DistributionOrder;
import cn.lili.modules.distribution.service.DistributionWalletAccountService;
import cn.lili.modules.distribution.support.DistributionRewardWalletSupport;
import cn.lili.modules.member.entity.dos.MemberShareBuyLog;
import cn.lili.modules.member.entity.vo.MemberShareBuyLogVO;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

/**
 * 分销订单、佣金明细与分享购买高精度金额单元测试
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class DistributionOrderDecimalTest {

    /**
     * 验证分销订单从店铺流水构造时直接承接高精度佣金且冲回金额初始为零
     */
    @Test
    @DisplayName("从StoreFlow构造DistributionOrder承接高精度分销佣金")
    void testDistributionOrderFromStoreFlow() {
        StoreFlow flow = new StoreFlow();
        flow.setMemberId("member_001");
        flow.setMemberName("测试买家");
        flow.setStoreId("store_001");
        flow.setStoreName("测试店铺");
        flow.setOrderSn("O202611250001");
        flow.setOrderItemSn("OI202611250001");
        flow.setGoodsId("G001");
        flow.setGoodsName("测试商品");
        flow.setSkuId("SKU001");
        flow.setSpecs("颜色:红色");
        flow.setImage("http://img.png");
        flow.setNum(3);
        flow.setDistributionRebate(new BigDecimal("18.88"));

        DistributionOrder order = new DistributionOrder(flow);

        assertThat(order.getMemberId()).isEqualTo("member_001");
        assertThat(order.getDirectCommission()).isEqualByComparingTo("18.88");
        assertThat(order.getSellBackRebate()).isEqualByComparingTo("0.00");
        assertThat(order.getInviteSellBackRebate()).isEqualByComparingTo("0.00");
    }

    /**
     * 验证分销奖励钱包支持类对直推与邀请佣金的剩余额核算及退款冲回
     */
    @Test
    @DisplayName("DistributionRewardWalletSupport精确核算剩余可退佣金与冲回")
    void testDistributionRewardWalletSupportRemainAndRefund() {
        DistributionWalletAccountService accountService = mock(DistributionWalletAccountService.class);
        DistributionRewardWalletSupport walletSupport = new DistributionRewardWalletSupport(accountService);

        DistributionOrder order = new DistributionOrder();
        order.setDistributionId("DIST_DIRECT_1");
        order.setInviteDistributionId("DIST_INVITE_1");
        order.setOrderItemSn("OI202611250002");
        order.setDirectCommission(new BigDecimal("15.75"));
        order.setInviteCommission(new BigDecimal("5.25"));
        order.setSellBackRebate(new BigDecimal("3.25"));
        order.setInviteSellBackRebate(new BigDecimal("1.25"));

        // 核算剩余佣金: 15.75 - 3.25 = 12.50, 5.25 - 1.25 = 4.00
        BigDecimal directRemain = walletSupport.directRemain(order);
        BigDecimal inviteRemain = walletSupport.inviteRemain(order);
        assertThat(directRemain).isEqualByComparingTo("12.50");
        assertThat(inviteRemain).isEqualByComparingTo("4.00");

        // 执行退款冲回
        walletSupport.refundCommissions(order, false);

        // 冲回后冲回字段更新为全额佣金
        assertThat(order.getSellBackRebate()).isEqualByComparingTo("15.75");
        assertThat(order.getInviteSellBackRebate()).isEqualByComparingTo("5.25");
        assertThat(walletSupport.directRemain(order)).isEqualByComparingTo("0.00");
        assertThat(walletSupport.inviteRemain(order)).isEqualByComparingTo("0.00");

        // 验证调用了底层冲回服务两次（直推与邀请）
        verify(accountService, times(2)).refundCommission(anyString(), any(BigDecimal.class), anyString(), anyString(), anyString());
    }

    /**
     * 验证分享购买记录与VO的高精度金额持久化模型
     */
    @Test
    @DisplayName("MemberShareBuyLog与VO的高精度金额承接")
    void testMemberShareBuyLogOrderAmount() {
        MemberShareBuyLog log = new MemberShareBuyLog();
        log.setInviterId("inviter_01");
        log.setInviteeId("invitee_01");
        log.setOrderSn("O202611250003");
        log.setOrderAmount(new BigDecimal("299.90"));
        log.setRewardExperience(50L);
        log.setRewardStatus("SUCCESS");

        assertThat(log.getOrderAmount()).isEqualByComparingTo("299.90");

        MemberShareBuyLogVO vo = new MemberShareBuyLogVO();
        vo.setId("log_01");
        vo.setInviterId("inviter_01");
        vo.setOrderSn("O202611250003");
        vo.setOrderAmount(new BigDecimal("299.90"));

        assertThat(vo.getOrderAmount()).isEqualByComparingTo("299.90");
    }
}
