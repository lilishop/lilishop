package cn.lili.modules.finance.serviceimpl;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.finance.entity.dto.FinanceReportSearchParams;
import cn.lili.modules.finance.entity.vo.PaymentMethodSummaryVO;
import cn.lili.modules.finance.entity.vo.PlatformPeriodReportVO;
import cn.lili.modules.finance.entity.vo.SettlementLedgerVO;
import cn.lili.modules.finance.entity.vo.StorePeriodSummaryVO;
import cn.lili.modules.finance.entity.vo.StoreSettlementSummaryVO;
import cn.lili.modules.finance.mapper.FinanceReportMapper;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.math.BigDecimal;
import java.util.Date;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * {@link FinanceReportServiceImpl} 单元测试。
 * <p>
 * 使用 Mock Mapper 验证时间范围解析、报表查询委托及十进制金额字段精确透传逻辑，不依赖数据库。
 */
@ExtendWith(MockitoExtension.class)
class FinanceReportServiceImplTest {

    @Mock
    private FinanceReportMapper financeReportMapper;

    private FinanceReportServiceImpl financeReportService;

    @BeforeEach
    void setUp() {
        financeReportService = new FinanceReportServiceImpl(financeReportMapper);
    }

    /**
     * 验证平台区间报表查询委托Mapper执行并保持BigDecimal金额精度。
     */
    @Test
    void platformPeriodReport_delegatesToMapper() {
        PlatformPeriodReportVO row = new PlatformPeriodReportVO();
        row.setPeriod("2026-06-01");
        row.setGmv(new BigDecimal("1000.15"));
        row.setRefundAmount(new BigDecimal("100.05"));
        row.setNetGmv(CurrencyUtil.subDecimal(row.getGmv(), row.getRefundAmount()));
        row.setCommissionIncome(new BigDecimal("50.10"));
        row.setStoreSettlementTotal(new BigDecimal("850.00"));

        when(financeReportMapper.platformPeriodReport(any(Date.class), any(Date.class), isNull(), eq("%Y-%m-%d")))
                .thenReturn(List.of(row));

        FinanceReportSearchParams params = new FinanceReportSearchParams();
        params.setStartDate("2026-06-01");
        params.setEndDate("2026-06-07");
        params.setGranularity(FinanceReportSearchParams.GRANULARITY_DAY);

        List<PlatformPeriodReportVO> result = financeReportService.platformPeriodReport(params);

        assertNotNull(result);
        assertEquals(1, result.size());
        assertEquals(new BigDecimal("900.10"), result.get(0).getNetGmv());
        assertEquals(BigDecimal.ZERO, result.get(0).getLotterySettlementPrice());
        verify(financeReportMapper).platformPeriodReport(any(Date.class), any(Date.class), isNull(), eq("%Y-%m-%d"));
    }

    /**
     * 验证店铺结算汇总VO各结算金额与账单状态金额十进制无损透传。
     */
    @Test
    void storeSettlementSummary_preservesBigDecimalPrecision() {
        StoreSettlementSummaryVO vo = new StoreSettlementSummaryVO();
        vo.setStoreId("STORE_1");
        vo.setStoreName("财务测试旗舰店");
        vo.setOrderPrice(new BigDecimal("19999.99"));
        vo.setRefundPrice(new BigDecimal("199.90"));
        vo.setCommissionPrice(new BigDecimal("990.05"));
        vo.setDistributionCommission(new BigDecimal("300.04"));
        vo.setSiteCouponCommission(new BigDecimal("120.00"));
        vo.setGiftCardSubsidy(new BigDecimal("50.00"));
        vo.setBillPrice(new BigDecimal("18680.00"));
        vo.setOutBillAmount(new BigDecimal("5000.00"));
        vo.setCheckBillAmount(new BigDecimal("3680.00"));
        vo.setCompleteBillAmount(new BigDecimal("10000.00"));

        when(financeReportMapper.storeSettlementSummary(any(Date.class), any(Date.class), eq("STORE_1")))
                .thenReturn(List.of(vo));

        FinanceReportSearchParams params = new FinanceReportSearchParams();
        params.setStartDate("2026-06-01");
        params.setEndDate("2026-06-30");
        params.setStoreId("STORE_1");

        List<StoreSettlementSummaryVO> result = financeReportService.storeSettlementSummary(params);

        assertEquals(1, result.size());
        StoreSettlementSummaryVO actual = result.get(0);
        assertEquals(new BigDecimal("18680.00"), actual.getBillPrice());
        assertEquals(BigDecimal.ZERO, actual.getLotterySettlementPrice());
        assertEquals(new BigDecimal("18680.00"),
                CurrencyUtil.addMoney(actual.getOutBillAmount(), actual.getCheckBillAmount(), actual.getCompleteBillAmount()));
    }

    /**
     * 验证支付方式汇总VO支付与退款金额高精度查询。
     */
    @Test
    void paymentMethodSummary_preservesBigDecimalPrecision() {
        PaymentMethodSummaryVO wechat = new PaymentMethodSummaryVO();
        wechat.setPeriod("2026-06-01");
        wechat.setPaymentName("WECHAT");
        wechat.setPayCount(12L);
        wechat.setPayAmount(new BigDecimal("1234.56"));
        wechat.setRefundCount(1L);
        wechat.setRefundAmount(new BigDecimal("34.56"));

        when(financeReportMapper.paymentMethodSummary(any(Date.class), any(Date.class), isNull()))
                .thenReturn(List.of(wechat));

        FinanceReportSearchParams params = new FinanceReportSearchParams();
        params.setStartDate("2026-06-01");
        params.setEndDate("2026-06-02");

        List<PaymentMethodSummaryVO> result = financeReportService.paymentMethodSummary(params);

        assertEquals(1, result.size());
        assertEquals(new BigDecimal("1200.00"),
                CurrencyUtil.subDecimal(result.get(0).getPayAmount(), result.get(0).getRefundAmount()));
    }

    /**
     * 验证结算台账VO与商家端周期汇总VO空值回退和十进制字段准确性。
     */
    @Test
    void settlementLedgerAndStorePeriodSummary_preservesBigDecimalPrecision() {
        SettlementLedgerVO ledger = new SettlementLedgerVO();
        ledger.setStoreId("STORE_2");
        ledger.setStoreName("台账测试店");
        ledger.setPendingFlowAmount(new BigDecimal("100.01"));
        ledger.setOutUnpaidAmount(new BigDecimal("200.02"));
        ledger.setCheckUnpaidAmount(new BigDecimal("300.03"));
        ledger.setPaidAmount(new BigDecimal("400.04"));

        when(financeReportMapper.settlementLedger("STORE_2")).thenReturn(List.of(ledger));
        when(financeReportMapper.storePeriodSummary(eq("STORE_2"), any(Date.class), any(Date.class))).thenReturn(null);

        FinanceReportSearchParams params = new FinanceReportSearchParams();
        params.setStoreId("STORE_2");
        params.setStartDate("2026-06-01");
        params.setEndDate("2026-06-02");

        List<SettlementLedgerVO> ledgers = financeReportService.settlementLedger(params);
        assertEquals(new BigDecimal("1000.10"),
                CurrencyUtil.addMoney(ledgers.get(0).getPendingFlowAmount(), ledgers.get(0).getOutUnpaidAmount(),
                        ledgers.get(0).getCheckUnpaidAmount(), ledgers.get(0).getPaidAmount()));

        StorePeriodSummaryVO emptySummary = financeReportService.storePeriodSummary("STORE_2", params);
        assertNotNull(emptySummary);
        assertEquals(BigDecimal.ZERO, emptySummary.getLotterySettlementPrice());
    }
}
