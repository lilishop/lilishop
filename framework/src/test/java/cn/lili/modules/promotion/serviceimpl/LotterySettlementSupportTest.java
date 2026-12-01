package cn.lili.modules.promotion.serviceimpl;

import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.mapper.StoreFlowMapper;
import cn.lili.modules.order.order.service.StoreFlowService;
import cn.lili.modules.store.entity.dos.Bill;
import cn.lili.modules.store.serviceimpl.BillServiceImpl;
import cn.hutool.core.date.DateTime;
import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import cn.lili.modules.promotion.support.LotterySettlementSupport;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;
import java.math.BigDecimal;
import java.util.Date;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 商品奖结算边界测试，验证售价快照全额入账、零现金零佣金和固定流水幂等。
 * 使用模拟数据库，不代替真实行锁、事务回滚和账期出账集成验证。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class LotterySettlementSupportTest {
    private final StoreFlowMapper flows = mock(StoreFlowMapper.class);
    private final LotterySettlementSupport support = new LotterySettlementSupport();
    private final Date completedAt = new Date(1795492800000L);
    private LotteryClaim claim;

    /**
     * 初始化已经发货且保留中奖售价的商家实物奖。
     */
    @BeforeEach
    void setup() {
        ReflectionTestUtils.setField(support, "flows", flows);
        claim = new LotteryClaim(); claim.setId("claim"); claim.setOrderSn("LOclaim"); claim.setStatus("SHIPPED");
        claim.setStoreId("store"); claim.setMemberId("member"); claim.setStoreName("商家店铺");
        claim.setGoodsName("保温杯"); claim.setSettlementPrice(new BigDecimal("18.20"));
        when(flows.insert(any(StoreFlow.class))).thenReturn(1);
    }

    /**
     * 以中奖售价全额进入正常账期，用户现金和各佣金均为0，避免计入订单完成奖励队列。
     */
    @Test
    void fullSnapshotPriceIsMerchantCreditWithoutBuyerPayment() {
        support.credit(claim, completedAt);
        ArgumentCaptor<StoreFlow> captured = ArgumentCaptor.forClass(StoreFlow.class);
        verify(flows).insert(captured.capture());
        StoreFlow flow = captured.getValue();
        assertThat(flow.getId()).isEqualTo("claim");
        assertThat(flow.getOrderSn()).isEqualTo("LOclaim");
        assertThat(flow.getStoreId()).isEqualTo("store");
        assertThat(flow.getBillPrice()).isEqualByComparingTo("18.20");
        assertThat(flow.getActivitySettlementPrice()).isEqualByComparingTo("18.20");
        assertThat(flow.getActivitySettlementType()).isEqualTo("LOTTERY");
        assertThat(flow.getFinalPrice()).isEqualByComparingTo("0");
        assertThat(flow.getCommissionPrice()).isEqualByComparingTo("0");
        assertThat(flow.getDistributionRebate()).isEqualByComparingTo("0");
        assertThat(flow.getOrderPromotionType()).isEqualTo("LOTTERY");
        assertThat(flow.getProfitSharingStatus()).isEqualTo("PROCESSING");
        assertThat(flow.getBillTime()).isEqualTo(completedAt);
        assertThat(claim.getSettlementFlowId()).isEqualTo("claim");
    }

    /**
     * 同一领奖记录重复执行沿用原流水，不追加第二笔商家应结。
     */
    @Test
    void identicalCreditIsIdempotent() {
        support.credit(claim, completedAt);
        ArgumentCaptor<StoreFlow> captured = ArgumentCaptor.forClass(StoreFlow.class);
        verify(flows).insert(captured.capture());
        when(flows.selectById("claim")).thenReturn(captured.getValue());
        support.credit(claim, completedAt);
        verify(flows, times(1)).insert(any(StoreFlow.class));
    }

    /**
     * 固定主键已有不同商家或金额时拒绝覆盖，避免串店和重复入账被错误掩盖。
     */
    @Test
    void mismatchedExistingFlowIsRejected() {
        support.credit(claim, completedAt);
        ArgumentCaptor<StoreFlow> captured = ArgumentCaptor.forClass(StoreFlow.class);
        verify(flows).insert(captured.capture());
        StoreFlow existing = captured.getValue();
        when(flows.selectById("claim")).thenReturn(existing);
        existing.setStoreId("other");
        assertThatThrownBy(() -> support.credit(claim, completedAt)).hasMessageContaining("不一致");
        existing.setStoreId("store"); existing.setBillPrice(new BigDecimal("99"));
        assertThatThrownBy(() -> support.credit(claim, completedAt)).hasMessageContaining("不一致");
        existing.setBillPrice(new BigDecimal("18.20")); existing.setActivitySettlementType("POINTS");
        assertThatThrownBy(() -> support.credit(claim, completedAt)).hasMessageContaining("不一致");
        verify(flows, times(1)).insert(any(StoreFlow.class));
    }

    /**
     * 无合法中奖金额依据不能猜测或舍入补记。
     */
    @Test
    void invalidSnapshotCannotBeCredited() {
        for (BigDecimal amount : new BigDecimal[]{null, BigDecimal.ZERO, new BigDecimal("-1"),
                new BigDecimal("1.001"), new BigDecimal("100000000")}) {
            claim.setSettlementPrice(amount);
            assertThatThrownBy(() -> support.credit(claim, completedAt)).hasMessageContaining("售价快照");
        }
        verifyNoInteractions(flows);
    }

    /**
     * 未填地址、待发货及过期奖品均不产生商家应结。
     */
    @Test
    void onlyShippedClaimCanSettle() {
        for (String status : new String[]{"PENDING_ADDRESS", "PENDING_SHIPMENT", "EXPIRED", "COMPLETED"}) {
            claim.setStatus(status);
            assertThatThrownBy(() -> support.credit(claim, completedAt)).hasMessageContaining("尚未发货");
        }
        verifyNoInteractions(flows);
    }

    /**
     * 写入失败不能标记入账成功，异常交由外层收货事务回滚。
     */
    @Test
    void failedInsertDoesNotMarkCredit() {
        when(flows.insert(any(StoreFlow.class))).thenReturn(0);
        assertThatThrownBy(() -> support.credit(claim, completedAt)).hasMessageContaining("保存失败");
        assertThat(claim.getSettlementFlowId()).isNull();
    }

    /**
     * 混合普通订单和抽奖商品出账时只取流水应结，抽奖明细不能被二次加到总额。
     */
    @Test
    void billIncludesLotteryCreditExactlyOnceAlongsideNormalOrders() {
        StoreFlowService flowService = mock(StoreFlowService.class);
        BillServiceImpl bills = new BillServiceImpl(
                mock(cn.lili.modules.store.mapper.BillMapper.class),
                mock(cn.lili.modules.store.service.StoreDetailService.class),
                flowService,
                mock(cn.lili.modules.finance.service.FinanceExportService.class),
                mock(cn.lili.modules.store.support.BillQuerySupport.class)
        );
        Bill income = new Bill(); income.setOrderPrice(new BigDecimal("100")); income.setBillPrice(new BigDecimal("108.20"));
        income.setLotterySettlementPrice(new BigDecimal("18.20"));
        Bill refunds = new Bill(); refunds.setBillPrice(new BigDecimal("10"));
        when(flowService.getOrderBill(any())).thenReturn(income);
        when(flowService.getRefundBill(any())).thenReturn(refunds);
        Bill result = new Bill();
        ReflectionTestUtils.invokeMethod(bills, "initBillPrice", result, "store", new Date(0), new DateTime(completedAt));
        assertThat(result.getOrderPrice()).isEqualByComparingTo("100");
        assertThat(result.getLotterySettlementPrice()).isEqualByComparingTo("18.20");
        assertThat(result.getBillPrice()).isEqualByComparingTo("98.20");
    }
}
