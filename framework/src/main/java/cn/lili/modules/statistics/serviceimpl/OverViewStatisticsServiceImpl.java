package cn.lili.modules.statistics.serviceimpl;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.order.cart.entity.enums.DeliveryMethodEnum;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.statistics.entity.dto.StatisticsQueryParam;
import cn.lili.modules.statistics.entity.vo.BusinessCompositionDataVO;
import cn.lili.modules.statistics.entity.vo.OrderOverviewVO;
import cn.lili.modules.statistics.entity.vo.OverViewDataVO;
import cn.lili.modules.statistics.entity.vo.OverViewMetricVO;
import cn.lili.modules.statistics.entity.vo.SourceDataVO;
import cn.lili.modules.statistics.service.OrderStatisticsService;
import cn.lili.modules.statistics.service.OverViewStatisticsService;
import cn.lili.modules.statistics.util.StatisticsDateUtil;
import cn.lili.modules.wallet.service.RechargeService;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;

import java.util.ArrayList;
import java.util.Date;
import java.util.List;

/**
 * @author Bulbasaur
 * @since 2025/08/25 7:07 下午
 */
@Service
public class OverViewStatisticsServiceImpl implements OverViewStatisticsService {

    @Autowired
    private RechargeService rechargeService;
    @Autowired
    private OrderStatisticsService orderStatisticsService;

    @Override
    public OverViewDataVO getOverViewDataVO(StatisticsQueryParam statisticsQueryParam) {
        Date[] dates = StatisticsDateUtil.getDateArray(statisticsQueryParam);
        Date[] previousDates = StatisticsDateUtil.getPreviousDateArray(dates);

        PeriodMetrics current = calcPeriodMetrics(dates);
        PeriodMetrics previous = calcPeriodMetrics(previousDates);

        OverViewDataVO overViewDataVO = new OverViewDataVO();
        overViewDataVO.setIncome(OverViewMetricVO.of(current.income, previous.income));
        overViewDataVO.setTurnover(OverViewMetricVO.of(current.turnover, previous.turnover));
        overViewDataVO.setDiscount(OverViewMetricVO.of(current.discount, previous.discount));
        overViewDataVO.setIncomeNoStoreValue(OverViewMetricVO.of(current.incomeNoStoreValue, previous.incomeNoStoreValue));
        overViewDataVO.setPayOrderNum(OverViewMetricVO.of(current.payOrderNum, previous.payOrderNum));
        overViewDataVO.setRecharge(OverViewMetricVO.of(current.recharge, previous.recharge));
        overViewDataVO.setRechargeUse(OverViewMetricVO.of(current.rechargeUse, previous.rechargeUse));
        return overViewDataVO;
    }

    /**
     * 计算单个周期的营业概况指标
     */
    private PeriodMetrics calcPeriodMetrics(Date[] dates) {
        PeriodMetrics metrics = new PeriodMetrics();
        //营业收入不含充值：订单扣除退款折扣后金额（不含储值充值）
        metrics.incomeNoStoreValue = nullToZero(orderStatisticsService.getPayOrderPrice(dates, null, null));
        //优惠金额
        metrics.discount = nullToZero(orderStatisticsService.getDiscountPrice(dates));
        //营业额 = 营业收入不含充值 + 优惠金额
        metrics.turnover = CurrencyUtil.add(metrics.incomeNoStoreValue, metrics.discount);
        //支付订单数
        metrics.payOrderNum = orderStatisticsService.getPayOrderNum(dates);
        //新增充值金额
        metrics.recharge = nullToZero(legacyRecharge(dates, null));
        //营业收入 = 营业收入不含充值 + 新增充值
        metrics.income = CurrencyUtil.add(metrics.incomeNoStoreValue, metrics.recharge);
        //使用储值本金：余额支付且扣除退款
        metrics.rechargeUse = nullToZero(orderStatisticsService.getPayOrderPrice(dates, PaymentMethodEnum.WALLET, null));
        return metrics;
    }

    private Double nullToZero(Double value) {
        return value == null ? 0D : value;
    }

    /**
     * 充值汇总使用十进制查询，仅在尚未迁移的统计VO边界转换，保留无数据时的null。
     * @param dates 统计时间范围
     * @param method 支付方式，null表示全部
     * @return 旧统计接口金额，单位元
     */
    private Double legacyRecharge(Date[] dates, PaymentMethodEnum method) {
        java.math.BigDecimal amount = rechargeService.getRecharge(dates, method);
        return amount == null ? null : amount.doubleValue();
    }

    private static class PeriodMetrics {
        Double income;
        Double turnover;
        Double discount;
        Double incomeNoStoreValue;
        Long payOrderNum;
        Double recharge;
        Double rechargeUse;
    }

    @Override
    public List<SourceDataVO> getSourceDataVOList(StatisticsQueryParam statisticsQueryParam) {
        Date[] dates = StatisticsDateUtil.getDateArray(statisticsQueryParam);
        List<SourceDataVO> sourceDataVOList = new ArrayList<>();
        //微信
        SourceDataVO sourceDataVO = new SourceDataVO();
        sourceDataVO.setPayType(PaymentMethodEnum.WECHAT.paymentName());

        sourceDataVO.setIncome(orderStatisticsService.getPayOrderPrice(dates, PaymentMethodEnum.WECHAT, null));
        sourceDataVO.setRecharge(legacyRecharge(dates, PaymentMethodEnum.WECHAT));
        sourceDataVO.setTotal(CurrencyUtil.add(sourceDataVO.getIncome(), sourceDataVO.getRecharge()));
        sourceDataVOList.add(sourceDataVO);

        //支付宝
        SourceDataVO zhifubao = new SourceDataVO();
        zhifubao.setPayType(PaymentMethodEnum.ALIPAY.paymentName());
        zhifubao.setIncome(orderStatisticsService.getPayOrderPrice(dates, PaymentMethodEnum.ALIPAY, null));
        zhifubao.setRecharge(legacyRecharge(dates, PaymentMethodEnum.ALIPAY));
        zhifubao.setTotal(CurrencyUtil.add(zhifubao.getIncome(), zhifubao.getRecharge()));
        sourceDataVOList.add(zhifubao);

        //线下支付
        SourceDataVO bankTransfer = new SourceDataVO();
        bankTransfer.setPayType(PaymentMethodEnum.BANK_TRANSFER.paymentName());
        bankTransfer.setIncome(orderStatisticsService.getPayOrderPrice(dates, PaymentMethodEnum.BANK_TRANSFER, null));
        bankTransfer.setRecharge(legacyRecharge(dates, PaymentMethodEnum.BANK_TRANSFER));
        bankTransfer.setTotal(CurrencyUtil.add(bankTransfer.getIncome(), bankTransfer.getRecharge()));
        sourceDataVOList.add(bankTransfer);

        //余额
        SourceDataVO wallet = new SourceDataVO();
        wallet.setPayType(PaymentMethodEnum.WALLET.paymentName());
        wallet.setIncome(orderStatisticsService.getPayOrderPrice(dates, PaymentMethodEnum.WALLET, null));
        wallet.setRecharge(legacyRecharge(dates, PaymentMethodEnum.WALLET));
        wallet.setTotal(CurrencyUtil.add(wallet.getIncome(), wallet.getRecharge()));
        sourceDataVOList.add(wallet);
        return sourceDataVOList;
    }

    @Override
    public BusinessCompositionDataVO businessCompositionDataVO(StatisticsQueryParam statisticsQueryParam) {
        Date[] dates = StatisticsDateUtil.getDateArray(statisticsQueryParam);
        BusinessCompositionDataVO businessCompositionDataVO = new BusinessCompositionDataVO();
        //-----订单分类构成-----

        businessCompositionDataVO.setStoreSelf(orderStatisticsService.getPayOrderPrice(dates, null, DeliveryMethodEnum.SELF_PICK_UP));
        businessCompositionDataVO.setExpress(orderStatisticsService.getPayOrderPrice(dates, null, DeliveryMethodEnum.LOGISTICS));
        businessCompositionDataVO.setOnline(orderStatisticsService.getPayOrderPrice(dates, null, DeliveryMethodEnum.VIRTUAL));

        //-----营业收入-----
        //商品销售
        businessCompositionDataVO.setIncome(orderStatisticsService.getGoodsPrice(dates));
        //运费
        businessCompositionDataVO.setFreight(orderStatisticsService.getFreight(dates));
        //商品返现（分销返佣）
        businessCompositionDataVO.setIncomeBack(orderStatisticsService.getDistribution(dates));
        //商品销售+费用构成
        businessCompositionDataVO.setIncomeComposition(
                CurrencyUtil.sub(CurrencyUtil.add(businessCompositionDataVO.getIncome(), businessCompositionDataVO.getFreight()),
                        businessCompositionDataVO.getIncomeBack()));

        //-----退款统计-----
        //退款订单笔数
        businessCompositionDataVO.setRefundOrderNum(orderStatisticsService.getRefundNum(dates));
        //退款金额
        businessCompositionDataVO.setRefund(orderStatisticsService.getRefundPrice(dates));
        //退款率
        businessCompositionDataVO.setRefundRate(orderStatisticsService.getRefundRate(dates));

        //-----消费指标-----
        //支付金额
        OrderOverviewVO overview = orderStatisticsService.overview(statisticsQueryParam);
        businessCompositionDataVO.setPay(overview.getPaymentAmount());
        //折后笔单价
        businessCompositionDataVO.setPrice(CurrencyUtil.div(overview.getPaymentAmount(), overview.getPaymentOrderNum()));
        //支付人数
        businessCompositionDataVO.setPayNum(overview.getPaymentsNum());
        //折后客单价
        businessCompositionDataVO.setPriceNum(CurrencyUtil.div(overview.getPaymentAmount(), overview.getPaymentsNum()));

        return businessCompositionDataVO;
    }
}
