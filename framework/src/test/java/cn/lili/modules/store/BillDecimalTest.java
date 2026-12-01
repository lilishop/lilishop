package cn.lili.modules.store;

import cn.hutool.core.date.DateTime;
import cn.lili.modules.finance.service.FinanceExportService;
import cn.lili.modules.order.order.service.StoreFlowService;
import cn.lili.modules.store.entity.dos.Bill;
import cn.lili.modules.store.mapper.BillMapper;
import cn.lili.modules.store.service.StoreDetailService;
import cn.lili.modules.store.serviceimpl.BillServiceImpl;
import cn.lili.modules.store.support.BillQuerySupport;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;
import java.util.Date;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 结算单金额汇总、出账计算及退款冲回十进制回归，不连接数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class BillDecimalTest {

    private final StoreFlowService flowService = mock(StoreFlowService.class);
    private final BillServiceImpl billService = new BillServiceImpl(
            mock(BillMapper.class),
            mock(StoreDetailService.class),
            flowService,
            mock(FinanceExportService.class),
            mock(BillQuerySupport.class)
    );

    /** 结算单初始化时正确累加各入账与退款明细，最终应结金额精确等于入款结算减退款结算。 */
    @Test
    void initBillPriceCalculatesExactTotalsAndNetSettlement() {
        Bill orderBill = new Bill();
        orderBill.setOrderPrice(new BigDecimal("1000.00"));
        orderBill.setCommissionPrice(new BigDecimal("50.00"));
        orderBill.setDistributionCommission(new BigDecimal("30.00"));
        orderBill.setSiteCouponCommission(new BigDecimal("20.00"));
        orderBill.setPointSettlementPrice(new BigDecimal("15.00"));
        orderBill.setKanjiaSettlementPrice(new BigDecimal("10.00"));
        orderBill.setGiftCardSubsidy(new BigDecimal("25.00"));
        orderBill.setLotterySettlementPrice(new BigDecimal("18.20"));
        orderBill.setBillPrice(new BigDecimal("945.00"));

        Bill refundBill = new Bill();
        refundBill.setRefundPrice(new BigDecimal("100.00"));
        refundBill.setRefundCommissionPrice(new BigDecimal("5.00"));
        refundBill.setDistributionRefundCommission(new BigDecimal("3.00"));
        refundBill.setSiteCouponRefundCommission(new BigDecimal("2.00"));
        refundBill.setPointRefundSettlementPrice(new BigDecimal("1.50"));
        refundBill.setKanjiaRefundSettlementPrice(new BigDecimal("1.00"));
        refundBill.setGiftCardRefundSubsidy(new BigDecimal("2.50"));
        refundBill.setBillPrice(new BigDecimal("94.50"));

        when(flowService.getOrderBill(any())).thenReturn(orderBill);
        when(flowService.getRefundBill(any())).thenReturn(refundBill);

        Bill bill = new Bill();
        ReflectionTestUtils.invokeMethod(billService, "initBillPrice", bill, "store1", new Date(0), new DateTime(100000L));

        assertThat(bill.getOrderPrice()).isEqualByComparingTo("1000.00");
        assertThat(bill.getRefundPrice()).isEqualByComparingTo("100.00");
        assertThat(bill.getCommissionPrice()).isEqualByComparingTo("50.00");
        assertThat(bill.getRefundCommissionPrice()).isEqualByComparingTo("5.00");
        assertThat(bill.getDistributionCommission()).isEqualByComparingTo("30.00");
        assertThat(bill.getDistributionRefundCommission()).isEqualByComparingTo("3.00");
        assertThat(bill.getSiteCouponCommission()).isEqualByComparingTo("20.00");
        assertThat(bill.getSiteCouponRefundCommission()).isEqualByComparingTo("2.00");
        assertThat(bill.getPointSettlementPrice()).isEqualByComparingTo("15.00");
        assertThat(bill.getPointRefundSettlementPrice()).isEqualByComparingTo("1.50");
        assertThat(bill.getKanjiaSettlementPrice()).isEqualByComparingTo("10.00");
        assertThat(bill.getKanjiaRefundSettlementPrice()).isEqualByComparingTo("1.00");
        assertThat(bill.getGiftCardSubsidy()).isEqualByComparingTo("25.00");
        assertThat(bill.getGiftCardRefundSubsidy()).isEqualByComparingTo("2.50");
        assertThat(bill.getLotterySettlementPrice()).isEqualByComparingTo("18.20");
        assertThat(bill.getBillPrice()).isEqualByComparingTo("850.50");
    }

    /** 当入账或退款流水为空时，安全填充零金额，不抛出空指针异常。 */
    @Test
    void initBillPriceHandlesNullFlowBillsSafely() {
        when(flowService.getOrderBill(any())).thenReturn(null);
        when(flowService.getRefundBill(any())).thenReturn(null);

        Bill bill = new Bill();
        ReflectionTestUtils.invokeMethod(billService, "initBillPrice", bill, "store1", new Date(0), new DateTime(100000L));

        assertThat(bill.getOrderPrice()).isNull();
        assertThat(bill.getBillPrice()).isEqualByComparingTo("0.00");
    }
}
