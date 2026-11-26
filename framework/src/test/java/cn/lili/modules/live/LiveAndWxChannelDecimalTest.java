package cn.lili.modules.live;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.goods.entity.dos.Commodity;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsInfo;
import cn.lili.modules.live.entity.dos.LiveCoupon;
import cn.lili.modules.live.entity.dos.LiveGoods;
import cn.lili.modules.live.entity.dos.LiveUser;
import cn.lili.modules.live.entity.vos.LiveOrderStatisticsVO;
import cn.lili.modules.wxchannels.entity.dos.WxChannelGoods;
import cn.lili.modules.wxchannels.entity.dos.WxChannelOrder;
import cn.lili.modules.wxchannels.entity.dos.WxChannelRefund;
import cn.lili.modules.wxchannels.entity.vo.WxChannelOverviewDailyVO;
import cn.lili.modules.wxchannels.entity.vo.WxChannelOverviewSummaryVO;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 小程序直播与微信视频号交易链路十进制高精度金额测试
 * 覆盖直播商品、直播优惠券、用户消费累加、直播订单统计客单价以及视频号商品与日报总额的高精度一致性
 *
 * @author Bulbasaur
 * @since 2026-11-26
 */
class LiveAndWxChannelDecimalTest {

    @Test
    @DisplayName("Commodity与GoodsInfo一口价及区间价十进制赋值与BeanUtil拷贝无损")
    void testCommodityAndGoodsInfoPrecision() {
        Commodity commodity = new Commodity();
        commodity.setPriceType(2);
        commodity.setPrice(new BigDecimal("199.99"));
        commodity.setPrice2(new BigDecimal("299.99"));

        GoodsInfo goodsInfo = new GoodsInfo(commodity);

        assertThat(goodsInfo.getPrice()).isEqualByComparingTo(new BigDecimal("199.99"));
        assertThat(goodsInfo.getPrice2()).isEqualByComparingTo(new BigDecimal("299.99"));
    }

    @Test
    @DisplayName("LiveCoupon优惠券面额与LiveGoods售价及原价高精度保持")
    void testLiveCouponAndLiveGoodsPrecision() {
        LiveCoupon coupon = new LiveCoupon();
        coupon.setCouponPrice(new BigDecimal("50.00"));
        assertThat(coupon.getCouponPrice()).isEqualByComparingTo(new BigDecimal("50.00"));

        LiveGoods liveGoods = new LiveGoods();
        liveGoods.setPrice(new BigDecimal("88.88"));
        liveGoods.setOriginPrice(new BigDecimal("128.00"));
        assertThat(liveGoods.getPrice()).isEqualByComparingTo(new BigDecimal("88.88"));
        assertThat(liveGoods.getOriginPrice()).isEqualByComparingTo(new BigDecimal("128.00"));
    }

    @Test
    @DisplayName("LiveUser累计消费金额高精度相加无浮点损耗")
    void testLiveUserAddAmountPrecision() {
        LiveUser liveUser = new LiveUser();
        liveUser.setAmount(new BigDecimal("19.99"));

        BigDecimal orderFlowPrice = new BigDecimal("80.01");
        BigDecimal updatedAmount = CurrencyUtil.addMoney(liveUser.getAmount(), orderFlowPrice);
        liveUser.setAmount(updatedAmount);

        assertThat(liveUser.getAmount()).isEqualByComparingTo(new BigDecimal("100.00"));
    }

    @Test
    @DisplayName("LiveOrderStatisticsVO成交金额汇总与客单价高精度计算四舍五入保留两位")
    void testLiveOrderStatisticsCalculation() {
        List<BigDecimal> orderPrices = List.of(
                new BigDecimal("100.10"),
                new BigDecimal("200.20"),
                new BigDecimal("300.35")
        );
        BigDecimal totalAmount = orderPrices.stream().reduce(BigDecimal.ZERO, CurrencyUtil::addMoney);
        assertThat(totalAmount).isEqualByComparingTo(new BigDecimal("600.65"));

        // 3笔订单客单价 = 600.65 / 3 = 200.21666... -> 200.22 (HALF_UP)
        BigDecimal averageOrderValue = CurrencyUtil.divDecimal(totalAmount, BigDecimal.valueOf(orderPrices.size()), 2, RoundingMode.HALF_UP);

        LiveOrderStatisticsVO vo = new LiveOrderStatisticsVO();
        vo.setTotalAmount(totalAmount);
        vo.setSalesVolume(orderPrices.size());
        vo.setAverageOrderValue(averageOrderValue);

        assertThat(vo.getTotalAmount()).isEqualByComparingTo(new BigDecimal("600.65"));
        assertThat(vo.getAverageOrderValue()).isEqualByComparingTo(new BigDecimal("200.22"));
    }

    @Test
    @DisplayName("WxChannelGoods从GoodsSku继承售价与成本价无损")
    void testWxChannelGoodsFromSkuPrecision() {
        GoodsSku sku = new GoodsSku();
        sku.setPrice(new BigDecimal("299.90"));
        sku.setCost(new BigDecimal("150.00"));

        WxChannelGoods channelGoods = new WxChannelGoods();
        channelGoods.setChannelPrice(sku.getPrice());
        channelGoods.setCostPrice(sku.getCost());

        assertThat(channelGoods.getChannelPrice()).isEqualByComparingTo(new BigDecimal("299.90"));
        assertThat(channelGoods.getCostPrice()).isEqualByComparingTo(new BigDecimal("150.00"));
    }

    @Test
    @DisplayName("WxChannelOverviewSummaryVO与DailyVO订单及退款高精度聚合计算")
    void testWxChannelOverviewAggregation() {
        WxChannelOrder order1 = new WxChannelOrder();
        order1.setScene("LIVE");
        order1.setAmount(new BigDecimal("120.50"));

        WxChannelOrder order2 = new WxChannelOrder();
        order2.setScene("WINDOW");
        order2.setAmount(new BigDecimal("80.50"));

        List<WxChannelOrder> orders = List.of(order1, order2);

        BigDecimal liveSales = orders.stream()
                .filter(o -> "LIVE".equals(o.getScene()))
                .map(WxChannelOrder::getAmount)
                .reduce(BigDecimal.ZERO, BigDecimal::add);

        BigDecimal totalSales = orders.stream()
                .map(WxChannelOrder::getAmount)
                .reduce(BigDecimal.ZERO, BigDecimal::add);

        WxChannelRefund refund = new WxChannelRefund();
        refund.setScene("LIVE");
        refund.setAmount(new BigDecimal("20.50"));

        WxChannelOverviewSummaryVO summaryVO = new WxChannelOverviewSummaryVO();
        summaryVO.setTotalSales(totalSales);
        summaryVO.setLiveSales(liveSales);
        summaryVO.setWindowSales(new BigDecimal("80.50"));
        summaryVO.setTotalRefund(refund.getAmount());
        summaryVO.setLiveRefund(refund.getAmount());
        summaryVO.setWindowRefund(BigDecimal.ZERO);

        assertThat(summaryVO.getTotalSales()).isEqualByComparingTo(new BigDecimal("201.00"));
        assertThat(summaryVO.getLiveSales()).isEqualByComparingTo(new BigDecimal("120.50"));
        assertThat(summaryVO.getWindowSales()).isEqualByComparingTo(new BigDecimal("80.50"));
        assertThat(summaryVO.getTotalRefund()).isEqualByComparingTo(new BigDecimal("20.50"));
        assertThat(summaryVO.getLiveRefund()).isEqualByComparingTo(new BigDecimal("20.50"));
        assertThat(summaryVO.getWindowRefund()).isEqualByComparingTo(BigDecimal.ZERO);

        WxChannelOverviewDailyVO dailyVO = new WxChannelOverviewDailyVO();
        dailyVO.setDate("2026-11-26");
        dailyVO.setTotalSales(summaryVO.getTotalSales());
        dailyVO.setLiveSales(summaryVO.getLiveSales());
        dailyVO.setWindowSales(summaryVO.getWindowSales());
        dailyVO.setTotalRefund(summaryVO.getTotalRefund());
        dailyVO.setLiveRefund(summaryVO.getLiveRefund());
        dailyVO.setWindowRefund(summaryVO.getWindowRefund());

        assertThat(dailyVO.getTotalSales()).isEqualByComparingTo(new BigDecimal("201.00"));
    }
}
