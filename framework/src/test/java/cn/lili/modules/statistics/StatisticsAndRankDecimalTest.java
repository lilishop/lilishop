package cn.lili.modules.statistics;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.statistics.entity.vo.BusinessCompositionDataVO;
import cn.lili.modules.statistics.entity.vo.CategoryStatisticsDataVO;
import cn.lili.modules.statistics.entity.vo.DataTrendVO;
import cn.lili.modules.statistics.entity.vo.DistributionOverviewVO;
import cn.lili.modules.statistics.entity.vo.DistributionRankVO;
import cn.lili.modules.statistics.entity.vo.GoodsRankVO;
import cn.lili.modules.statistics.entity.vo.GoodsStatisticsDataVO;
import cn.lili.modules.statistics.entity.vo.IndexStatisticsVO;
import cn.lili.modules.statistics.entity.vo.MarketingOverviewVO;
import cn.lili.modules.statistics.entity.vo.OrderOverviewVO;
import cn.lili.modules.statistics.entity.vo.OrderStatisticsDataVO;
import cn.lili.modules.statistics.entity.vo.RefundOrderStatisticsDataVO;
import cn.lili.modules.statistics.entity.vo.SourceDataVO;
import cn.lili.modules.statistics.entity.vo.StoreIndexStatisticsVO;
import cn.lili.modules.statistics.entity.vo.StoreStatisticsDataVO;
import cn.lili.modules.statistics.entity.vo.TradeTrendVO;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * 统计与排行分析链路十进制精度测试
 * 覆盖店铺统计、订单统计、退款统计、商品统计、分类统计、商品排行、分销排行及营业构成的高精度金额与纯十进制运算
 *
 * @author Bulbasaur
 * @since 2026-11-26
 */
class StatisticsAndRankDecimalTest {

    @Test
    @DisplayName("测试店铺统计、订单统计与退款统计VO金额高精度存取")
    void testStoreOrderAndRefundStatisticsVOPrecision() {
        StoreStatisticsDataVO storeVO = new StoreStatisticsDataVO();
        storeVO.setStoreId("STORE_100");
        storeVO.setStoreName("测试旗舰店");
        storeVO.setPrice(new BigDecimal("123456.78"));
        storeVO.setNum("888");

        assertEquals(new BigDecimal("123456.78"), storeVO.getPrice());

        OrderStatisticsDataVO orderVO = new OrderStatisticsDataVO();
        orderVO.setStoreName("测试旗舰店");
        orderVO.setMemberName("张三");
        orderVO.setPrice(new BigDecimal("999.99"));
        orderVO.setOrderItemSn("OI_123456");

        assertEquals(new BigDecimal("999.99"), orderVO.getPrice());

        RefundOrderStatisticsDataVO refundVO = new RefundOrderStatisticsDataVO();
        refundVO.setRefundSn("REF_1001");
        refundVO.setStoreName("测试旗舰店");
        refundVO.setFinalPrice(new BigDecimal("88.88"));

        assertEquals(new BigDecimal("88.88"), refundVO.getFinalPrice());
    }

    @Test
    @DisplayName("测试商品统计与分类统计VO销售金额高精度保留")
    void testGoodsAndCategoryStatisticsVOPrecision() {
        GoodsStatisticsDataVO goodsVO = new GoodsStatisticsDataVO();
        goodsVO.setGoodsId("G_1001");
        goodsVO.setGoodsName("高精度测试手机");
        goodsVO.setOrderNum(150L);
        goodsVO.setNum("200");
        goodsVO.setPrice(new BigDecimal("599900.00"));

        assertEquals(new BigDecimal("599900.00"), goodsVO.getPrice());

        CategoryStatisticsDataVO categoryVO = new CategoryStatisticsDataVO();
        categoryVO.setCategoryId("CAT_100");
        categoryVO.setCategoryName("数码手机");
        categoryVO.setNum("500");
        categoryVO.setPrice(new BigDecimal("1234567.89"));

        assertEquals(new BigDecimal("1234567.89"), categoryVO.getPrice());
    }

    @Test
    @DisplayName("测试商品排行榜净销售额计算（销售额-退款额）与高精度严格比较排序")
    void testGoodsRankVONetSalesAndComparisonPrecision() {
        List<GoodsRankVO> sales = new ArrayList<>();

        // SKU 1: 销售额 1000.05，退款 0.05 -> 净销售额 1000.00
        GoodsRankVO s1 = new GoodsRankVO();
        s1.setSkuId("SKU_1");
        s1.setSkuName("商品1");
        s1.setAmount(new BigDecimal("1000.05"));
        sales.add(s1);

        // SKU 2: 销售额 1000.04，退款 0.03 -> 净销售额 1000.01 (高于SKU 1的一分钱差异)
        GoodsRankVO s2 = new GoodsRankVO();
        s2.setSkuId("SKU_2");
        s2.setSkuName("商品2");
        s2.setAmount(new BigDecimal("1000.04"));
        sales.add(s2);

        // SKU 3: 销售额 500.50，退款 100.25 -> 净销售额 400.25
        GoodsRankVO s3 = new GoodsRankVO();
        s3.setSkuId("SKU_3");
        s3.setSkuName("商品3");
        s3.setAmount(new BigDecimal("500.50"));
        sales.add(s3);

        Map<String, BigDecimal> refundMap = new HashMap<>();
        refundMap.put("SKU_1", new BigDecimal("0.05"));
        refundMap.put("SKU_2", new BigDecimal("0.03"));
        refundMap.put("SKU_3", new BigDecimal("100.25"));

        for (GoodsRankVO s : sales) {
            BigDecimal refund = refundMap.getOrDefault(s.getSkuId(), BigDecimal.ZERO);
            BigDecimal saleAmount = s.getAmount() == null ? BigDecimal.ZERO : s.getAmount();
            s.setAmount(CurrencyUtil.subDecimal(saleAmount, refund));
        }

        sales.sort((a, b) -> {
            BigDecimal bAmt = b.getAmount() == null ? BigDecimal.ZERO : b.getAmount();
            BigDecimal aAmt = a.getAmount() == null ? BigDecimal.ZERO : a.getAmount();
            return bAmt.compareTo(aAmt);
        });

        assertEquals("SKU_2", sales.get(0).getSkuId());
        assertEquals(new BigDecimal("1000.01"), sales.get(0).getAmount());

        assertEquals("SKU_1", sales.get(1).getSkuId());
        assertEquals(new BigDecimal("1000.00"), sales.get(1).getAmount());

        assertEquals("SKU_3", sales.get(2).getSkuId());
        assertEquals(new BigDecimal("400.25"), sales.get(2).getAmount());
    }

    @Test
    @DisplayName("测试分销排行VO初始默认值与高精度分销金额存取")
    void testDistributionRankVODefaultAndPrecision() {
        DistributionRankVO defaultRank = new DistributionRankVO();
        assertEquals(BigDecimal.ZERO, defaultRank.getAmount());
        assertEquals(0L, defaultRank.getNum());

        DistributionRankVO distributor = new DistributionRankVO();
        distributor.setId("DIST_100");
        distributor.setName("金牌分销商");
        distributor.setAmount(new BigDecimal("98765.43"));
        distributor.setNum(128L);
        distributor.setRank(1);

        assertEquals(new BigDecimal("98765.43"), distributor.getAmount());
        assertEquals(1, distributor.getRank());
    }

    @Test
    @DisplayName("测试营业构成VO纯十进制运算（收入构成、折后笔单价与折后客单价）")
    void testBusinessCompositionDataVOCalculation() {
        BusinessCompositionDataVO vo = new BusinessCompositionDataVO();

        // 订单分类构成
        vo.setStoreSelf(new BigDecimal("15000.50"));
        vo.setExpress(new BigDecimal("30000.00"));
        vo.setOnline(new BigDecimal("5000.00"));

        // 营业收入
        BigDecimal income = new BigDecimal("50000.12");
        BigDecimal freight = new BigDecimal("120.00");
        BigDecimal incomeBack = new BigDecimal("1500.55");
        vo.setIncome(income);
        vo.setFreight(freight);
        vo.setIncomeBack(incomeBack);

        // 商品销售+费用构成 = (income + freight) - incomeBack = (50000.12 + 120.00) - 1500.55 = 48619.57
        BigDecimal incomeComposition = CurrencyUtil.subDecimal(CurrencyUtil.addMoney(income, freight), incomeBack);
        vo.setIncomeComposition(incomeComposition);

        // 退款
        vo.setRefundOrderNum(3L);
        vo.setRefund(new BigDecimal("2500.25"));
        vo.setRefundRate(0.05);

        // 消费指标
        BigDecimal pay = new BigDecimal("45000.00");
        vo.setPay(pay);
        long paymentOrderNum = 15L;
        long paymentsNum = 12L;
        vo.setPrice(CurrencyUtil.divDecimal(pay, BigDecimal.valueOf(paymentOrderNum), 2, RoundingMode.HALF_UP));
        vo.setPayNum(paymentsNum);
        vo.setPriceNum(CurrencyUtil.divDecimal(pay, BigDecimal.valueOf(paymentsNum), 2, RoundingMode.HALF_UP));

        assertEquals(new BigDecimal("48619.57"), vo.getIncomeComposition());
        // 45000.00 / 15 = 3000.00
        assertEquals(new BigDecimal("3000.00"), vo.getPrice());
        // 45000.00 / 12 = 3750.00
        assertEquals(new BigDecimal("3750.00"), vo.getPriceNum());
        assertEquals(Double.valueOf(0.05), vo.getRefundRate());
    }

    @Test
    @DisplayName("测试订单统计图表零填充默认值纯十进制BigDecimal.ZERO")
    void testOrderStatisticsChartZeroPaddingPrecision() {
        OrderStatisticsDataVO item = new OrderStatisticsDataVO();
        item.setPrice(BigDecimal.ZERO);

        assertEquals(BigDecimal.ZERO, item.getPrice());
    }

    /**
     * 验证订单概览VO空值回退为 BigDecimal.ZERO 及十进制金额存取精度。
     */
    @Test
    @DisplayName("测试订单概览VO空值回退与十进制金额存取")
    void testOrderOverviewVODefaultAndPrecision() {
        OrderOverviewVO empty = new OrderOverviewVO();
        assertEquals(BigDecimal.ZERO, empty.getOrderAmount());
        assertEquals(BigDecimal.ZERO, empty.getPaymentAmount());
        assertEquals(BigDecimal.ZERO, empty.getRefundOrderPrice());

        OrderOverviewVO overview = new OrderOverviewVO();
        overview.setOrderAmount(new BigDecimal("10000.55"));
        overview.setPaymentAmount(new BigDecimal("9800.45"));
        overview.setRefundOrderPrice(new BigDecimal("200.10"));
        assertEquals(new BigDecimal("9600.35"),
                CurrencyUtil.subDecimal(overview.getPaymentAmount(), overview.getRefundOrderPrice()));
    }

    /**
     * 验证交易趋势VO与数据概况趋势VO默认零值及营业额透传。
     */
    @Test
    @DisplayName("测试交易趋势与数据趋势VO十进制金额精度")
    void testTradeTrendAndDataTrendVOPrecision() {
        TradeTrendVO trade = new TradeTrendVO();
        assertEquals(BigDecimal.ZERO, trade.getOrderAmount());
        assertEquals(BigDecimal.ZERO, trade.getPaymentAmount());
        assertEquals(BigDecimal.ZERO, trade.getRefundOrderPrice());

        trade.setOrderAmount(new BigDecimal("888.88"));
        trade.setPaymentAmount(new BigDecimal("777.77"));
        trade.setRefundOrderPrice(new BigDecimal("11.11"));

        DataTrendVO dataTrend = new DataTrendVO();
        assertEquals(BigDecimal.ZERO, dataTrend.getTurnover());
        dataTrend.setTurnover(trade.getPaymentAmount());
        assertEquals(new BigDecimal("777.77"), dataTrend.getTurnover());
    }

    /**
     * 验证收款构成VO营业收入与新增储值十进制合计无浮点误差。
     */
    @Test
    @DisplayName("测试收款构成VO收入与储值十进制合计")
    void testSourceDataVOTotalAggregation() {
        SourceDataVO source = new SourceDataVO();
        source.setPayType("WECHAT");
        source.setIncome(new BigDecimal("1234.56"));
        source.setRecharge(new BigDecimal("0.44"));
        source.setTotal(CurrencyUtil.addMoney(source.getIncome(), source.getRecharge()));

        assertEquals(new BigDecimal("1235.00"), source.getTotal());
    }

    /**
     * 验证首页、店铺首页、分销概况与营销概况VO十进制金额字段与默认值。
     */
    @Test
    @DisplayName("测试首页、分销与营销概况VO十进制金额精度")
    void testIndexDistributionAndMarketingOverviewVOPrecision() {
        IndexStatisticsVO indexVO = new IndexStatisticsVO();
        indexVO.setTodayOrderPrice(new BigDecimal("6666.66"));
        assertEquals(new BigDecimal("6666.66"), indexVO.getTodayOrderPrice());

        StoreIndexStatisticsVO storeIndexVO = new StoreIndexStatisticsVO();
        storeIndexVO.setOrderPrice(new BigDecimal("3333.33"));
        assertEquals(new BigDecimal("3333.33"), storeIndexVO.getOrderPrice());

        DistributionOverviewVO distVO = new DistributionOverviewVO();
        assertEquals(BigDecimal.ZERO, distVO.getDistributionOrderAmount());
        assertEquals(BigDecimal.ZERO, distVO.getSettledCommission());
        assertEquals(BigDecimal.ZERO, distVO.getPendingCommission());
        assertEquals(BigDecimal.ZERO, distVO.getCashAmount());
        distVO.setSettledCommission(new BigDecimal("120.50"));
        distVO.setPendingCommission(new BigDecimal("79.50"));
        assertEquals(new BigDecimal("200.00"),
                CurrencyUtil.addMoney(distVO.getSettledCommission(), distVO.getPendingCommission()));

        MarketingOverviewVO marketingVO = new MarketingOverviewVO();
        assertEquals(BigDecimal.ZERO, marketingVO.getDiscountAmount());
        marketingVO.setDiscountAmount(new BigDecimal("456.78"));
        assertEquals(new BigDecimal("456.78"), marketingVO.getDiscountAmount());
    }
}
