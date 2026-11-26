package cn.lili.modules.statistics;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.statistics.entity.vo.GoodsComparisonReportVO;
import cn.lili.modules.statistics.entity.vo.GoodsSalesRangeVO;
import cn.lili.modules.statistics.entity.vo.GoodsSalesSummaryReportVO;
import cn.lili.modules.statistics.entity.vo.MemberOverviewVO;
import cn.lili.modules.statistics.entity.vo.OverViewMetricVO;
import cn.lili.modules.statistics.entity.vo.SalesOrderDetailReportVO;
import cn.lili.modules.statistics.entity.vo.StorePerformanceReportVO;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.math.RoundingMode;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * 销售业绩与商品对比分析报表十进制精度测试
 * 覆盖店铺业绩报表、商品同比环比报表、商品销售汇总报表与销售订单明细报表的纯 BigDecimal 运算与字段精度
 *
 * @author Bulbasaur
 * @since 2026-11-26
 */
class SalesReportDecimalTest {

    /**
     * 验证店铺业绩报表营业额、营业收入、笔单价及同比/环比差额纯十进制计算。
     */
    @Test
    @DisplayName("测试店铺业绩报表十进制营业额、营业收入、笔单价与差额")
    void testStorePerformanceReportDecimal() {
        StorePerformanceReportVO vo = new StorePerformanceReportVO();
        BigDecimal payAmount = new BigDecimal("1000.15");
        BigDecimal refundAmount = new BigDecimal("100.05");
        BigDecimal discountAmount = new BigDecimal("50.25");
        long payOrderCount = 3L;

        vo.setPayAmount(payAmount);
        vo.setRefundAmount(refundAmount);
        vo.setDiscountAmount(discountAmount);
        vo.setPayOrderCount(payOrderCount);
        vo.setTurnover(CurrencyUtil.addMoney(payAmount, discountAmount));
        vo.setOperatingIncome(CurrencyUtil.subDecimal(payAmount, refundAmount));
        vo.setAvgOrderPrice(CurrencyUtil.divDecimal(payAmount, BigDecimal.valueOf(payOrderCount), 2, RoundingMode.HALF_UP));

        BigDecimal momIncome = new BigDecimal("800.05");
        BigDecimal yoyIncome = new BigDecimal("700.00");
        vo.setMomDiff(CurrencyUtil.subDecimal(vo.getOperatingIncome(), momIncome));
        vo.setYoyDiff(CurrencyUtil.subDecimal(vo.getOperatingIncome(), yoyIncome));

        assertEquals(new BigDecimal("1050.40"), vo.getTurnover());
        assertEquals(new BigDecimal("900.10"), vo.getOperatingIncome());
        // 1000.15 / 3 = 333.3833... -> 333.38
        assertEquals(new BigDecimal("333.38"), vo.getAvgOrderPrice());
        assertEquals(new BigDecimal("100.05"), vo.getMomDiff());
        assertEquals(new BigDecimal("200.10"), vo.getYoyDiff());
    }

    /**
     * 验证商品同比环比报表与区间销售聚合VO十进制差额精度。
     */
    @Test
    @DisplayName("测试商品同比环比报表十进制销售额与差额")
    void testGoodsComparisonReportDecimal() {
        GoodsSalesRangeVO current = new GoodsSalesRangeVO();
        current.setGoodsId("G1");
        current.setSalesAmount(new BigDecimal("1234.56"));
        current.setSalesNum(10L);

        GoodsComparisonReportVO vo = new GoodsComparisonReportVO();
        vo.setSalesAmount(current.getSalesAmount());
        vo.setTotalSalesAmount(new BigDecimal("5000.00"));
        vo.setMomAmount(new BigDecimal("1000.06"));
        vo.setMomDiff(CurrencyUtil.subDecimal(vo.getSalesAmount(), vo.getMomAmount()));
        vo.setYoyAmount(new BigDecimal("999.99"));
        vo.setYoyDiff(CurrencyUtil.subDecimal(vo.getSalesAmount(), vo.getYoyAmount()));

        assertEquals(new BigDecimal("234.50"), vo.getMomDiff());
        assertEquals(new BigDecimal("234.57"), vo.getYoyDiff());
    }

    /**
     * 验证商品销售汇总报表净销售额、平均单价与售价金额纯十进制计算。
     */
    @Test
    @DisplayName("测试商品销售汇总报表净销售额、平均单价与售价金额")
    void testGoodsSalesSummaryReportDecimal() {
        GoodsSalesSummaryReportVO vo = new GoodsSalesSummaryReportVO();
        BigDecimal salesAmount = new BigDecimal("500.00");
        BigDecimal refundAmount = new BigDecimal("49.95");
        BigDecimal discountAmount = new BigDecimal("20.05");
        long salesNum = 6L;

        vo.setSalesNum(salesNum);
        vo.setSalesAmount(salesAmount);
        vo.setRefundAmount(refundAmount);
        vo.setDiscountAmount(discountAmount);
        vo.setNetAmount(CurrencyUtil.subDecimal(salesAmount, refundAmount));
        vo.setAvgPrice(CurrencyUtil.divDecimal(salesAmount, BigDecimal.valueOf(salesNum), 2, RoundingMode.HALF_UP));
        vo.setSalePriceAmount(CurrencyUtil.addMoney(salesAmount, discountAmount));

        assertEquals(new BigDecimal("450.05"), vo.getNetAmount());
        // 500.00 / 6 = 83.3333... -> 83.33
        assertEquals(new BigDecimal("83.33"), vo.getAvgPrice());
        assertEquals(new BigDecimal("520.05"), vo.getSalePriceAmount());
    }

    /**
     * 验证销售订单明细报表成交金额、平台券优惠与售价金额十进制合计。
     */
    @Test
    @DisplayName("测试销售订单明细报表成交金额与平台券合计")
    void testSalesOrderDetailReportDecimal() {
        SalesOrderDetailReportVO vo = new SalesOrderDetailReportVO();
        BigDecimal transactionAmount = new BigDecimal("189.90");
        BigDecimal siteCoupon = new BigDecimal("10.10");

        vo.setTransactionAmount(transactionAmount);
        vo.setSiteCouponPrice(siteCoupon);
        vo.setDiscountAmount(siteCoupon);
        vo.setSalePriceAmount(CurrencyUtil.addMoney(transactionAmount, siteCoupon));

        assertEquals(new BigDecimal("200.00"), vo.getSalePriceAmount());
    }

    /**
     * 验证 OverViewMetricVO 十进制环比构建方法（增长、下降、上期为零及持平边界）。
     */
    @Test
    @DisplayName("测试统计环比指标VO纯BigDecimal计算与边界")
    void testOverViewMetricVODecimalComparison() {
        OverViewMetricVO up = OverViewMetricVO.of(new BigDecimal("150.00"), new BigDecimal("100.00"));
        assertEquals(new BigDecimal("150.00"), up.getCurrent());
        assertEquals(new BigDecimal("100.00"), up.getLastPeriod());
        assertEquals("+50%", up.getRate());
        assertEquals("UP", up.getTrend());

        OverViewMetricVO down = OverViewMetricVO.of(new BigDecimal("67.00"), new BigDecimal("100.00"));
        assertEquals("-33%", down.getRate());
        assertEquals("DOWN", down.getTrend());

        OverViewMetricVO fromZero = OverViewMetricVO.of(new BigDecimal("10.50"), BigDecimal.ZERO);
        assertEquals("+100%", fromZero.getRate());
        assertEquals("UP", fromZero.getTrend());

        OverViewMetricVO flat = OverViewMetricVO.of(BigDecimal.ZERO, BigDecimal.ZERO);
        assertEquals("0%", flat.getRate());
        assertEquals("FLAT", flat.getTrend());
    }

    /**
     * 验证会员概况VO支付金额与客单价纯 BigDecimal 除法及环比指标精确性。
     */
    @Test
    @DisplayName("测试会员概况VO支付金额与客单价十进制精度")
    void testMemberOverviewCustomerPriceDecimal() {
        BigDecimal curPay = new BigDecimal("1000.00");
        BigDecimal lastPay = new BigDecimal("800.00");
        BigDecimal curCustomerPrice = CurrencyUtil.divDecimal(curPay, BigDecimal.valueOf(3L), 2, RoundingMode.HALF_UP);
        BigDecimal lastCustomerPrice = CurrencyUtil.divDecimal(lastPay, BigDecimal.valueOf(4L), 2, RoundingMode.HALF_UP);

        MemberOverviewVO vo = new MemberOverviewVO();
        vo.setPayAmount(OverViewMetricVO.of(curPay, lastPay));
        vo.setCustomerPrice(OverViewMetricVO.of(curCustomerPrice, lastCustomerPrice));

        assertEquals(new BigDecimal("1000.00"), vo.getPayAmount().getCurrent());
        assertEquals("+25%", vo.getPayAmount().getRate());
        // 1000.00 / 3 = 333.33, 800.00 / 4 = 200.00 -> (333.33 - 200.00) / 200.00 * 100 = +67%
        assertEquals(new BigDecimal("333.33"), vo.getCustomerPrice().getCurrent());
        assertEquals("+67%", vo.getCustomerPrice().getRate());
    }
}
