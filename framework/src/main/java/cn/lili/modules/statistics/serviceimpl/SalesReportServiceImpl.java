package cn.lili.modules.statistics.serviceimpl;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.StringUtils;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.finance.export.FinanceExportHelper;
import cn.lili.modules.statistics.entity.dto.SalesReportQueryParam;
import cn.lili.modules.statistics.entity.vo.GoodsComparisonReportVO;
import cn.lili.modules.statistics.entity.vo.GoodsSalesRangeVO;
import cn.lili.modules.statistics.entity.vo.GoodsSalesSummaryReportVO;
import cn.lili.modules.statistics.entity.vo.OverViewMetricVO;
import cn.lili.modules.statistics.entity.vo.SalesOrderDetailReportVO;
import cn.lili.modules.statistics.entity.vo.StoreOrderStatsVO;
import cn.lili.modules.statistics.entity.vo.StorePerformanceReportVO;
import cn.lili.modules.statistics.mapper.SalesReportMapper;
import cn.lili.modules.statistics.service.SalesReportService;
import cn.lili.modules.statistics.util.StatisticsDateUtil;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.service.StoreService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import jakarta.servlet.http.HttpServletResponse;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * 销售报表服务实现
 *
 * @author Bulbasaur
 * @since 2026/07/20
 */
@Service
@RequiredArgsConstructor
public class SalesReportServiceImpl implements SalesReportService {

    private static final String SORT_NUM = "NUM";

    /** 销售报表数据访问层 */
    private final SalesReportMapper salesReportMapper;
    /** 店铺服务 */
    private final StoreService storeService;

    @Override
    public IPage<StorePerformanceReportVO> storePerformance(SalesReportQueryParam param, PageVO pageVO) {
        return buildStorePerformance(param, PageUtil.initPage(pageVO));
    }

    @Override
    public IPage<GoodsComparisonReportVO> goodsComparison(SalesReportQueryParam param, PageVO pageVO) {
        return buildGoodsComparison(param, PageUtil.initPage(pageVO));
    }

    @Override
    public IPage<SalesOrderDetailReportVO> salesOrderDetail(SalesReportQueryParam param, PageVO pageVO) {
        Date[] dates = StatisticsDateUtil.getDateArray(param);
        QueryWrapper<SalesOrderDetailReportVO> qw = buildOrderDetailWrapper(param, dates);
        qw.orderByDesc("sf.create_time");
        IPage<SalesOrderDetailReportVO> page = salesReportMapper.salesOrderDetail(PageUtil.initPage(pageVO), qw);
        page.getRecords().forEach(this::fillOrderDetailMetrics);
        return page;
    }

    @Override
    public IPage<GoodsSalesSummaryReportVO> goodsSalesSummary(SalesReportQueryParam param, PageVO pageVO) {
        Date[] dates = StatisticsDateUtil.getDateArray(param);
        QueryWrapper<GoodsSalesSummaryReportVO> baseQw = buildGoodsSummaryWrapper(param, dates);
        BigDecimal totalNetAmount = nullSafeDecimal(salesReportMapper.sumGoodsNetSalesAmount(baseQw));

        QueryWrapper<GoodsSalesSummaryReportVO> qw = buildGoodsSummaryWrapper(param, dates);
        applyGoodsSummarySort(qw, param);
        qw.groupBy("goods_id", "goods_name");
        IPage<GoodsSalesSummaryReportVO> page = salesReportMapper.goodsSalesSummary(PageUtil.initPage(pageVO), qw);
        page.getRecords().forEach(row -> fillGoodsSummaryMetrics(row, totalNetAmount));
        return page;
    }

    @Override
    public void exportStorePerformance(HttpServletResponse response, SalesReportQueryParam param) {
        List<StorePerformanceReportVO> data = listStorePerformance(param);
        FinanceExportHelper.checkRowLimit(data.size());
        FinanceExportHelper.writeExcel(response, "店铺业绩报表", writer -> {
            FinanceExportHelper.useSheet(writer, "店铺业绩报表");
            writer.writeHeadRow(List.of("店铺名称", "订单支付笔数", "支付金额", "营业额", "优惠金额", "折扣率",
                    "营业收入", "营业收入占比", "笔单价", "退款笔数", "订单退款金额", "下单转化率", "支付转化率",
                    "环比差额", "环比增长率", "同比差额", "同比增长率"));
            writeRows(writer, data.stream().map(row -> List.<Object>of(
                    row.getStoreName(), row.getPayOrderCount(), row.getPayAmount(), row.getTurnover(),
                    row.getDiscountAmount(), formatPercent(row.getDiscountRate()), row.getOperatingIncome(),
                    formatPercent(row.getOperatingIncomePercent()), row.getAvgOrderPrice(), row.getRefundCount(),
                    row.getRefundAmount(), row.getOrderConversionRate(), row.getPayConversionRate(),
                    row.getMomDiff(), row.getMomRate(), row.getYoyDiff(), row.getYoyRate()
            )).toList());
        });
    }

    @Override
    public void exportGoodsComparison(HttpServletResponse response, SalesReportQueryParam param) {
        List<GoodsComparisonReportVO> data = listGoodsComparison(param);
        FinanceExportHelper.checkRowLimit(data.size());
        FinanceExportHelper.writeExcel(response, "商品同比环比报表", writer -> {
            FinanceExportHelper.useSheet(writer, "商品同比环比报表");
            writer.writeHeadRow(List.of("商品名称", "时间", "商品销售金额", "商品销售总金额", "占比",
                    "环比", "环比率", "环比差额", "同比", "同比率", "同比差额", "商品销售数", "销售占比", "店铺名称"));
            writeRows(writer, data.stream().map(row -> List.<Object>of(
                    row.getGoodsName(), row.getReportTime(), row.getSalesAmount(), row.getTotalSalesAmount(),
                    formatPercent(row.getAmountPercent()), row.getMomAmount(), row.getMomRate(), row.getMomDiff(),
                    row.getYoyAmount(), row.getYoyRate(), row.getYoyDiff(), row.getSalesNum(),
                    formatPercent(row.getSalesNumPercent()), row.getStoreName()
            )).toList());
        });
    }

    @Override
    public void exportSalesOrderDetail(HttpServletResponse response, SalesReportQueryParam param) {
        Date[] dates = StatisticsDateUtil.getDateArray(param);
        QueryWrapper<SalesOrderDetailReportVO> qw = buildOrderDetailWrapper(param, dates);
        qw.orderByDesc("sf.create_time");
        List<SalesOrderDetailReportVO> data = salesReportMapper.salesOrderDetailList(qw);
        data.forEach(this::fillOrderDetailMetrics);
        FinanceExportHelper.checkRowLimit(data.size());
        FinanceExportHelper.writeExcel(response, "销售订单明细报表", writer -> {
            FinanceExportHelper.useSheet(writer, "销售订单明细");
            writer.writeHeadRow(List.of("订单编号|售后单号", "发生时间", "交易类型", "成交数量", "成交金额",
                    "售价金额", "优惠金额", "收款明细", "优惠明细", "订单来源"));
            writeRows(writer, data.stream().map(row -> List.<Object>of(
                    row.getOrderRefundSn(), row.getOccurTime(), row.getFlowTypeName(), row.getNum(),
                    row.getTransactionAmount(), row.getSalePriceAmount(), row.getDiscountAmount(),
                    row.getPaymentDetail(), row.getDiscountDetail(), formatClientType(row.getClientType())
            )).toList());
        });
    }

    @Override
    public void exportGoodsSalesSummary(HttpServletResponse response, SalesReportQueryParam param) {
        Date[] dates = StatisticsDateUtil.getDateArray(param);
        QueryWrapper<GoodsSalesSummaryReportVO> baseQw = buildGoodsSummaryWrapper(param, dates);
        BigDecimal totalNetAmount = nullSafeDecimal(salesReportMapper.sumGoodsNetSalesAmount(baseQw));

        QueryWrapper<GoodsSalesSummaryReportVO> qw = buildGoodsSummaryWrapper(param, dates);
        applyGoodsSummarySort(qw, param);
        qw.groupBy("goods_id", "goods_name");
        List<GoodsSalesSummaryReportVO> data = salesReportMapper.goodsSalesSummaryList(qw);
        data.forEach(row -> fillGoodsSummaryMetrics(row, totalNetAmount));
        FinanceExportHelper.checkRowLimit(data.size());
        FinanceExportHelper.writeExcel(response, "商品销售汇总报表", writer -> {
            FinanceExportHelper.useSheet(writer, "商品销售汇总");
            writer.writeHeadRow(List.of("销售商品", "商品ID", "商品销售数量", "商品销售金额", "商品退货数量",
                    "商品退款金额", "商品净销售数量", "商品净销售金额", "占净销售金额百分比", "商品平均单价",
                    "商品售价金额", "商品优惠金额"));
            writeRows(writer, data.stream().map(row -> List.<Object>of(
                    row.getGoodsName(), row.getGoodsId(), row.getSalesNum(), row.getSalesAmount(),
                    row.getRefundNum(), row.getRefundAmount(), row.getNetNum(), row.getNetAmount(),
                    formatPercent(row.getNetAmountPercent()), row.getAvgPrice(),
                    row.getSalePriceAmount(), row.getDiscountAmount()
            )).toList());
        });
    }

    /**
     * 构建店铺业绩报表分页数据，并补齐同环比、转化率与店铺名称
     *
     * @param param 查询参数
     * @param page  分页对象
     * @return 店铺业绩报表分页结果
     */
    private IPage<StorePerformanceReportVO> buildStorePerformance(SalesReportQueryParam param, Page<StorePerformanceReportVO> page) {
        Date[] currentDates = StatisticsDateUtil.getDateArray(param);
        Date[] momDates = StatisticsDateUtil.getPreviousDateArray(currentDates);
        Date[] yoyDates = StatisticsDateUtil.getYearOnYearDateArray(currentDates);
        boolean byDay = Boolean.TRUE.equals(param.getGroupByDay());

        QueryWrapper<StorePerformanceReportVO> totalQw = buildStoreFlowWrapper(param, currentDates);
        BigDecimal totalOperatingIncome = nullSafeDecimal(salesReportMapper.sumOperatingIncome(totalQw));

        QueryWrapper<StorePerformanceReportVO> qw = buildStoreFlowWrapper(param, currentDates);
        IPage<StorePerformanceReportVO> currentPage;
        if (byDay) {
            qw.groupBy("DATE_FORMAT(create_time,'%Y-%m-%d')");
            qw.orderByDesc("reportDate");
            currentPage = salesReportMapper.storePerformanceByDay(page, qw);
        } else {
            qw.groupBy("store_id");
            qw.orderByDesc("payAmount");
            currentPage = salesReportMapper.storePerformanceByStore(page, qw);
        }

        List<String> keys = currentPage.getRecords().stream()
                .map(row -> storePerformanceKey(row, byDay))
                .filter(Objects::nonNull)
                .collect(Collectors.toList());

        Map<String, StorePerformanceReportVO> momMap = loadStorePerformanceMap(param, momDates, keys, byDay);
        Map<String, StorePerformanceReportVO> yoyMap = loadStorePerformanceMap(param, yoyDates, keys, byDay);
        Map<String, Long> orderCountMap = loadStoreOrderCountMap(param, currentDates);
        Map<String, Long> uvMap = loadStoreUvMap(param, currentDates);

        List<StorePerformanceReportVO> rows = new ArrayList<>();
        for (StorePerformanceReportVO current : currentPage.getRecords()) {
            String key = storePerformanceKey(current, byDay);
            StorePerformanceReportVO mom = momMap.get(key);
            StorePerformanceReportVO yoy = yoyMap.get(key);
            String statsStoreId = current.getStoreId();
            enrichStorePerformanceRow(current, mom, yoy, totalOperatingIncome,
                    orderCountMap.getOrDefault(statsStoreId, 0L),
                    uvMap.getOrDefault(statsStoreId, 0L));
            rows.add(current);
        }
        fillStoreName(rows);
        return PageUtil.convertPage(currentPage, rows);
    }

    /**
     * 构建商品同比环比报表分页数据，并补齐占比与店铺名称
     *
     * @param param 查询参数
     * @param page  分页对象
     * @return 商品同比环比报表分页结果
     */
    private IPage<GoodsComparisonReportVO> buildGoodsComparison(SalesReportQueryParam param, Page<GoodsSalesRangeVO> page) {
        Date[] currentDates = resolveComparisonDates(param);
        Date[] momDates = StatisticsDateUtil.getPreviousDateArray(currentDates);
        Date[] yoyDates = StatisticsDateUtil.getYearOnYearDateArray(currentDates);
        String reportTime = formatReportTime(currentDates, param);

        QueryWrapper<GoodsSalesRangeVO> totalQw = buildGoodsRangeWrapper(param, currentDates);
        BigDecimal totalSalesAmount = nullSafeDecimal(salesReportMapper.sumSalesAmount(totalQw));
        long totalSalesNum = nullSafeLong(salesReportMapper.sumSalesNum(totalQw));

        QueryWrapper<GoodsSalesRangeVO> currentQw = buildGoodsRangeWrapper(param, currentDates);
        applyGoodsSort(currentQw, param);
        currentQw.groupBy("goods_id", "goods_name", "store_id");

        IPage<GoodsSalesRangeVO> currentPage = salesReportMapper.goodsSalesByRange(page, currentQw);
        List<String> keys = currentPage.getRecords().stream()
                .map(this::goodsStoreKey)
                .filter(Objects::nonNull)
                .collect(Collectors.toList());

        Map<String, GoodsSalesRangeVO> momMap = loadGoodsRangeMap(param, momDates, keys);
        Map<String, GoodsSalesRangeVO> yoyMap = loadGoodsRangeMap(param, yoyDates, keys);

        List<GoodsComparisonReportVO> rows = new ArrayList<>();
        for (GoodsSalesRangeVO current : currentPage.getRecords()) {
            rows.add(buildGoodsComparisonRow(current, momMap, yoyMap, reportTime, totalSalesAmount, totalSalesNum));
        }
        fillGoodsComparisonStoreName(rows);
        return PageUtil.convertPage(currentPage, rows);
    }

    /**
     * 查询导出上限内的店铺业绩报表全量记录
     *
     * @param param 查询参数
     * @return 店铺业绩报表记录列表
     */
    private List<StorePerformanceReportVO> listStorePerformance(SalesReportQueryParam param) {
        Page<StorePerformanceReportVO> page = exportPage();
        return buildStorePerformance(param, page).getRecords();
    }

    /**
     * 补齐单行店铺业绩的营业额、营业收入、占比、转化率及同环比指标
     *
     * @param row                  当前周期业绩行
     * @param mom                  环比周期业绩行
     * @param yoy                  同比周期业绩行
     * @param totalOperatingIncome 总营业收入
     * @param orderCount           下单笔数
     * @param uvNum                访客数
     */
    private void enrichStorePerformanceRow(StorePerformanceReportVO row,
                                           StorePerformanceReportVO mom,
                                           StorePerformanceReportVO yoy,
                                           BigDecimal totalOperatingIncome,
                                           long orderCount,
                                           long uvNum) {
        BigDecimal payAmount = nullSafeDecimal(row.getPayAmount());
        BigDecimal refundAmount = nullSafeDecimal(row.getRefundAmount());
        BigDecimal discountAmount = nullSafeDecimal(row.getDiscountAmount());
        long payOrderCount = nullSafeLong(row.getPayOrderCount());
        BigDecimal turnover = CurrencyUtil.addMoney(payAmount, discountAmount);
        BigDecimal operatingIncome = CurrencyUtil.subDecimal(payAmount, refundAmount);

        row.setPayAmount(payAmount);
        row.setRefundAmount(refundAmount);
        row.setDiscountAmount(discountAmount);
        row.setPayOrderCount(payOrderCount);
        row.setRefundCount(nullSafeLong(row.getRefundCount()));
        row.setTurnover(turnover);
        row.setDiscountRate(calcPercent(discountAmount, turnover));
        row.setOperatingIncome(operatingIncome);
        row.setOperatingIncomePercent(calcPercent(operatingIncome, totalOperatingIncome));
        row.setAvgOrderPrice(payOrderCount == 0
                ? BigDecimal.ZERO
                : CurrencyUtil.divDecimal(payAmount, BigDecimal.valueOf(payOrderCount), 2, RoundingMode.HALF_UP));
        row.setOrderConversionRate(formatConversionRate(orderCount, uvNum));
        row.setPayConversionRate(formatConversionRate(payOrderCount, orderCount));

        BigDecimal momIncome = mom == null ? BigDecimal.ZERO : calcOperatingIncome(mom);
        BigDecimal yoyIncome = yoy == null ? BigDecimal.ZERO : calcOperatingIncome(yoy);
        OverViewMetricVO momMetric = OverViewMetricVO.of(operatingIncome, momIncome);
        OverViewMetricVO yoyMetric = OverViewMetricVO.of(operatingIncome, yoyIncome);
        row.setMomDiff(CurrencyUtil.subDecimal(operatingIncome, momIncome));
        row.setMomRate(momMetric.getRate());
        row.setYoyDiff(CurrencyUtil.subDecimal(operatingIncome, yoyIncome));
        row.setYoyRate(yoyMetric.getRate());
    }

    /**
     * 计算单行业绩的营业收入（支付金额减退款金额）
     *
     * @param row 店铺业绩行
     * @return 营业收入
     */
    private BigDecimal calcOperatingIncome(StorePerformanceReportVO row) {
        return CurrencyUtil.subDecimal(nullSafeDecimal(row.getPayAmount()), nullSafeDecimal(row.getRefundAmount()));
    }

    /**
     * 按对比周期批量加载店铺业绩映射表
     *
     * @param param 查询参数
     * @param dates 对比周期起止时间
     * @param keys  主维度键值集合（日期或店铺 ID）
     * @param byDay 是否按日分组
     * @return 键值到业绩行的映射
     */
    private Map<String, StorePerformanceReportVO> loadStorePerformanceMap(SalesReportQueryParam param,
                                                                        Date[] dates,
                                                                        List<String> keys,
                                                                        boolean byDay) {
        if (keys == null || keys.isEmpty()) {
            return Map.of();
        }
        QueryWrapper<StorePerformanceReportVO> qw = buildStoreFlowWrapper(param, dates);
        List<StorePerformanceReportVO> list;
        if (byDay) {
            qw.in("DATE_FORMAT(create_time,'%Y-%m-%d')", keys);
            qw.groupBy("DATE_FORMAT(create_time,'%Y-%m-%d')");
            list = salesReportMapper.storePerformanceByDayList(qw);
        } else {
            qw.in("store_id", keys);
            qw.groupBy("store_id");
            list = salesReportMapper.storePerformanceByStoreList(qw);
        }
        Map<String, StorePerformanceReportVO> map = new HashMap<>();
        for (StorePerformanceReportVO item : list) {
            map.put(storePerformanceKey(item, byDay), item);
        }
        return map;
    }

    /**
     * 加载周期内各店铺下单笔数映射
     *
     * @param param 查询参数
     * @param dates 统计起止时间
     * @return 店铺 ID 到下单笔数的映射
     */
    private Map<String, Long> loadStoreOrderCountMap(SalesReportQueryParam param, Date[] dates) {
        QueryWrapper<StoreOrderStatsVO> qw = new QueryWrapper<>();
        qw.between("create_time", dates[0], dates[1]);
        qw.eq("delete_flag", false);
        qw.eq(StringUtils.isNotEmpty(param.getStoreId()), "store_id", param.getStoreId());
        List<StoreOrderStatsVO> list = salesReportMapper.storeOrderCountList(qw);
        Map<String, Long> map = new HashMap<>();
        for (StoreOrderStatsVO item : list) {
            map.put(item.getStoreId(), nullSafeLong(item.getOrderCount()));
        }
        return map;
    }

    /**
     * 加载周期内各店铺访客数（UV）映射
     *
     * @param param 查询参数
     * @param dates 统计起止时间
     * @return 店铺 ID 到 UV 的映射
     */
    private Map<String, Long> loadStoreUvMap(SalesReportQueryParam param, Date[] dates) {
        QueryWrapper<StoreOrderStatsVO> qw = new QueryWrapper<>();
        qw.between("date", dates[0], dates[1]);
        qw.ne("store_id", "-1");
        qw.eq(StringUtils.isNotEmpty(param.getStoreId()), "store_id", param.getStoreId());
        List<StoreOrderStatsVO> list = salesReportMapper.storeUvList(qw);
        Map<String, Long> map = new HashMap<>();
        for (StoreOrderStatsVO item : list) {
            map.put(item.getStoreId(), nullSafeLong(item.getUvNum()));
        }
        return map;
    }

    /**
     * 提取店铺业绩行的聚合维度键（按日取日期，按店取店铺 ID）
     *
     * @param row   店铺业绩行
     * @param byDay 是否按日分组
     * @return 维度键
     */
    private String storePerformanceKey(StorePerformanceReportVO row, boolean byDay) {
        if (row == null) {
            return null;
        }
        if (byDay) {
            return row.getReportDate();
        }
        return row.getStoreId();
    }

    /**
     * 计算并格式化转化率百分比（上限截断为 100%）
     *
     * @param numerator   分子
     * @param denominator 分母
     * @return 百分比字符串
     */
    private String formatConversionRate(long numerator, long denominator) {
        if (denominator == 0L) {
            return "0%";
        }
        double rate = (double) numerator / denominator;
        if (rate > 1D) {
            rate = 1D;
        }
        return Math.round(rate * 100) + "%";
    }

    /**
     * 查询导出上限内的商品同比环比报表全量记录
     *
     * @param param 查询参数
     * @return 商品同比环比报表记录列表
     */
    private List<GoodsComparisonReportVO> listGoodsComparison(SalesReportQueryParam param) {
        Page<GoodsSalesRangeVO> page = exportPage();
        return buildGoodsComparison(param, page).getRecords();
    }

    /**
     * 组装单行商品同比环比报表数据
     *
     * @param current          当前周期商品销售记录
     * @param momMap           环比周期商品销售映射
     * @param yoyMap           同比周期商品销售映射
     * @param reportTime       展示用报表时间文本
     * @param totalSalesAmount 周期总销售金额
     * @param totalSalesNum    周期总销售件数
     * @return 商品同比环比报表行
     */
    private GoodsComparisonReportVO buildGoodsComparisonRow(GoodsSalesRangeVO current,
                                                            Map<String, GoodsSalesRangeVO> momMap,
                                                            Map<String, GoodsSalesRangeVO> yoyMap,
                                                            String reportTime,
                                                            BigDecimal totalSalesAmount,
                                                            long totalSalesNum) {
        GoodsComparisonReportVO vo = new GoodsComparisonReportVO();
        vo.setGoodsId(current.getGoodsId());
        vo.setGoodsName(current.getGoodsName());
        vo.setStoreId(current.getStoreId());
        vo.setReportTime(reportTime);

        BigDecimal curAmount = nullSafeDecimal(current.getSalesAmount());
        long curNum = nullSafeLong(current.getSalesNum());
        vo.setSalesAmount(curAmount);
        vo.setTotalSalesAmount(totalSalesAmount);
        vo.setAmountPercent(calcPercent(curAmount, totalSalesAmount));
        vo.setSalesNum(curNum);
        vo.setSalesNumPercent(calcPercent(curNum, totalSalesNum));

        GoodsSalesRangeVO mom = momMap.get(goodsStoreKey(current));
        BigDecimal momAmount = mom == null ? BigDecimal.ZERO : nullSafeDecimal(mom.getSalesAmount());
        OverViewMetricVO amountMom = OverViewMetricVO.of(curAmount, momAmount);
        vo.setMomAmount(momAmount);
        vo.setMomRate(amountMom.getRate());
        vo.setMomDiff(CurrencyUtil.subDecimal(curAmount, momAmount));

        GoodsSalesRangeVO yoy = yoyMap.get(goodsStoreKey(current));
        BigDecimal yoyAmount = yoy == null ? BigDecimal.ZERO : nullSafeDecimal(yoy.getSalesAmount());
        OverViewMetricVO amountYoy = OverViewMetricVO.of(curAmount, yoyAmount);
        vo.setYoyAmount(yoyAmount);
        vo.setYoyRate(amountYoy.getRate());
        vo.setYoyDiff(CurrencyUtil.subDecimal(curAmount, yoyAmount));
        return vo;
    }

    /**
     * 按对比周期批量加载商品区间销售映射表
     *
     * @param param 查询参数
     * @param dates 对比周期起止时间
     * @param keys  商品与店铺复合键集合
     * @return 复合键到商品销售记录的映射
     */
    private Map<String, GoodsSalesRangeVO> loadGoodsRangeMap(SalesReportQueryParam param, Date[] dates, List<String> keys) {
        if (keys == null || keys.isEmpty()) {
            return Map.of();
        }
        List<String> goodsIds = keys.stream()
                .map(this::goodsIdFromKey)
                .filter(Objects::nonNull)
                .distinct()
                .collect(Collectors.toList());
        if (goodsIds.isEmpty()) {
            return Map.of();
        }
        QueryWrapper<GoodsSalesRangeVO> qw = buildGoodsRangeWrapper(param, dates);
        qw.in("goods_id", goodsIds);
        qw.groupBy("goods_id", "goods_name", "store_id");
        List<GoodsSalesRangeVO> list = salesReportMapper.goodsSalesByRangeList(qw);
        Map<String, GoodsSalesRangeVO> map = new HashMap<>();
        for (GoodsSalesRangeVO item : list) {
            map.put(goodsStoreKey(item), item);
        }
        return map;
    }

    /**
     * 构造商品区间销售查询包装器
     *
     * @param param 查询参数
     * @param dates 统计起止时间
     * @return 查询包装器
     */
    private QueryWrapper<GoodsSalesRangeVO> buildGoodsRangeWrapper(SalesReportQueryParam param, Date[] dates) {
        QueryWrapper<GoodsSalesRangeVO> qw = new QueryWrapper<>();
        qw.between("create_time", dates[0], dates[1]);
        qw.eq(StringUtils.isNotEmpty(param.getStoreId()), "store_id", param.getStoreId());
        qw.eq(StringUtils.isNotEmpty(param.getCategoryId()), "category_id", param.getCategoryId());
        qw.eq(StringUtils.isNotEmpty(param.getGoodsId()), "goods_id", param.getGoodsId());
        if (StringUtils.isNotEmpty(param.getKeyword())) {
            qw.like("goods_name", param.getKeyword());
        }
        if (StringUtils.isNotEmpty(param.getBrandId())) {
            qw.apply("goods_id IN (SELECT id FROM li_goods WHERE brand_id = {0} AND delete_flag = 0)", param.getBrandId());
        }
        if (StringUtils.isNotEmpty(param.getClientType())) {
            qw.apply("order_sn IN (SELECT sn FROM li_order WHERE client_type = {0} AND delete_flag = 0)", param.getClientType());
        }
        return qw;
    }

    /**
     * 解析商品同比环比报表的起止时间范围
     *
     * @param param 查询参数
     * @return 起止时间数组
     */
    private Date[] resolveComparisonDates(SalesReportQueryParam param) {
        if ("DAY".equalsIgnoreCase(param.getReportDateType()) && param.getQueryDate() != null) {
            return StatisticsDateUtil.getDateArray(param.getQueryDate());
        }
        return StatisticsDateUtil.getDateArray(param);
    }

    /**
     * 为商品区间销售查询附加排序规则
     *
     * @param qw    查询包装器
     * @param param 查询参数
     */
    private void applyGoodsSort(QueryWrapper<GoodsSalesRangeVO> qw, SalesReportQueryParam param) {
        if (SORT_NUM.equalsIgnoreCase(param.getSortType())) {
            qw.orderByDesc("salesNum");
        } else {
            qw.orderByDesc("salesAmount");
        }
    }

    /**
     * 生成商品与店铺的复合关联键
     *
     * @param item 商品销售记录
     * @return 复合键（{@code goodsId_storeId}）
     */
    private String goodsStoreKey(GoodsSalesRangeVO item) {
        if (item == null || item.getGoodsId() == null) {
            return null;
        }
        return item.getGoodsId() + "_" + Objects.toString(item.getStoreId(), "");
    }

    /**
     * 从商品与店铺复合键中截取商品 ID
     *
     * @param key 复合键
     * @return 商品 ID
     */
    private String goodsIdFromKey(String key) {
        if (StringUtils.isEmpty(key)) {
            return null;
        }
        int idx = key.indexOf('_');
        return idx < 0 ? key : key.substring(0, idx);
    }

    /**
     * 格式化报表时间展示区间文本
     *
     * @param dates 起止时间数组
     * @param param 查询参数
     * @return 格式化后的时间文本
     */
    private String formatReportTime(Date[] dates, SalesReportQueryParam param) {
        SimpleDateFormat sdf = new SimpleDateFormat("yyyy-MM-dd");
        if ("DAY".equalsIgnoreCase(param.getReportDateType())) {
            return sdf.format(dates[0]);
        }
        String start = sdf.format(dates[0]);
        String end = sdf.format(dates[1]);
        if (start.equals(end)) {
            return start;
        }
        return start + " ~ " + end;
    }

    /**
     * 计算金额占比百分比（分母为 0 时返回 0）
     *
     * @param part  分子金额
     * @param total 分母总金额
     * @return 百分比数值
     */
    private double calcPercent(BigDecimal part, BigDecimal total) {
        if (total == null || total.compareTo(BigDecimal.ZERO) == 0) {
            return 0D;
        }
        return CurrencyUtil.divDecimal(
                CurrencyUtil.mulDecimal(nullSafeDecimal(part), BigDecimal.valueOf(100)),
                total, 4, RoundingMode.HALF_UP).doubleValue();
    }

    /**
     * 计算数量占比百分比（分母为 0 时返回 0）
     *
     * @param part  分子数量
     * @param total 分母总数量
     * @return 百分比数值
     */
    private double calcPercent(long part, long total) {
        return total == 0L ? 0D : (double) part / total * 100;
    }

    /**
     * 将百分比数值格式化为保留两位小数的百分号字符串
     *
     * @param value 百分比数值
     * @return 格式化后的字符串
     */
    private String formatPercent(Double value) {
        if (value == null) {
            return "0%";
        }
        return String.format("%.2f%%", value);
    }

    /**
     * 创建受导出上限约束的单页分页对象
     *
     * @param <T> 记录类型
     * @return 导出分页对象
     */
    private <T> Page<T> exportPage() {
        return new Page<>(1, FinanceExportHelper.MAX_EXPORT_ROWS);
    }

    /**
     * 构造店铺业绩流水查询包装器
     *
     * @param param 查询参数
     * @param dates 统计起止时间
     * @return 查询包装器
     */
    private QueryWrapper<StorePerformanceReportVO> buildStoreFlowWrapper(SalesReportQueryParam param, Date[] dates) {
        QueryWrapper<StorePerformanceReportVO> qw = new QueryWrapper<>();
        qw.between("create_time", dates[0], dates[1]);
        qw.eq(StringUtils.isNotEmpty(param.getStoreId()), "store_id", param.getStoreId());
        return qw;
    }

    /**
     * 构造商品销售汇总查询包装器
     *
     * @param param 查询参数
     * @param dates 统计起止时间
     * @return 查询包装器
     */
    private QueryWrapper<GoodsSalesSummaryReportVO> buildGoodsSummaryWrapper(SalesReportQueryParam param, Date[] dates) {
        QueryWrapper<GoodsSalesSummaryReportVO> qw = new QueryWrapper<>();
        qw.between("create_time", dates[0], dates[1]);
        qw.eq(StringUtils.isNotEmpty(param.getStoreId()), "store_id", param.getStoreId());
        qw.eq(StringUtils.isNotEmpty(param.getCategoryId()), "category_id", param.getCategoryId());
        qw.eq(StringUtils.isNotEmpty(param.getGoodsId()), "goods_id", param.getGoodsId());
        if (StringUtils.isNotEmpty(param.getKeyword())) {
            qw.like("goods_name", param.getKeyword());
        }
        return qw;
    }

    /**
     * 构造销售订单明细查询包装器
     *
     * @param param 查询参数
     * @param dates 统计起止时间
     * @return 查询包装器
     */
    private QueryWrapper<SalesOrderDetailReportVO> buildOrderDetailWrapper(SalesReportQueryParam param, Date[] dates) {
        QueryWrapper<SalesOrderDetailReportVO> qw = new QueryWrapper<>();
        qw.between("sf.create_time", dates[0], dates[1]);
        qw.eq(StringUtils.isNotEmpty(param.getStoreId()), "sf.store_id", param.getStoreId());
        qw.eq(StringUtils.isNotEmpty(param.getOrderSn()), "sf.order_sn", param.getOrderSn());
        qw.like(StringUtils.isNotEmpty(param.getMemberName()), "sf.member_name", param.getMemberName());
        qw.eq(StringUtils.isNotEmpty(param.getClientType()), "o.client_type", param.getClientType());
        if (StringUtils.isNotEmpty(param.getKeyword())) {
            qw.like("sf.goods_name", param.getKeyword());
        }
        if (StringUtils.isNotEmpty(param.getGoodsId())) {
            qw.eq("sf.goods_id", param.getGoodsId());
        }
        return qw;
    }

    /**
     * 补齐单行销售订单明细的金额与展示字段
     *
     * @param row 销售订单明细行
     */
    private void fillOrderDetailMetrics(SalesOrderDetailReportVO row) {
        BigDecimal transactionAmount = nullSafeDecimal(row.getTransactionAmount());
        BigDecimal siteCoupon = nullSafeDecimal(row.getSiteCouponPrice());
        BigDecimal discountAmount = siteCoupon;

        row.setTransactionAmount(transactionAmount);
        row.setDiscountAmount(discountAmount);
        row.setSalePriceAmount(CurrencyUtil.addMoney(transactionAmount, discountAmount));
        row.setOrderRefundSn(buildOrderRefundSn(row.getOrderSn(), row.getRefundSn()));
        row.setFlowTypeName(formatFlowType(row.getFlowType()));
        row.setPaymentDetail(formatPaymentDetail(row.getPaymentName()));
        row.setDiscountDetail(buildDiscountDetail(siteCoupon));
    }

    /**
     * 拼接订单号与售后单号展示文案
     *
     * @param orderSn  订单编号
     * @param refundSn 售后单号
     * @return 展示单号文本
     */
    private String buildOrderRefundSn(String orderSn, String refundSn) {
        if (StringUtils.isNotEmpty(refundSn)) {
            return StringUtils.isNotEmpty(orderSn) ? orderSn + " | " + refundSn : refundSn;
        }
        return orderSn;
    }

    /**
     * 将流水类型编码转换为中文展示文案
     *
     * @param flowType 流水类型编码
     * @return 中文展示文案
     */
    private String formatFlowType(String flowType) {
        if ("PAY".equalsIgnoreCase(flowType)) {
            return "支付";
        }
        if ("REFUND".equalsIgnoreCase(flowType)) {
            return "退款";
        }
        return flowType;
    }

    /**
     * 将支付方式编码转换为中文展示文案
     *
     * @param paymentName 支付方式编码
     * @return 中文支付方式名称
     */
    private String formatPaymentDetail(String paymentName) {
        if (StringUtils.isEmpty(paymentName)) {
            return "";
        }
        return switch (paymentName) {
            case "WECHAT" -> "微信支付";
            case "ALIPAY" -> "支付宝";
            case "WALLET" -> "余额支付";
            case "BANK_TRANSFER" -> "线下转账";
            default -> paymentName;
        };
    }

    /**
     * 构造优惠明细文本
     *
     * @param siteCoupon 平台券优惠金额
     * @return 优惠明细描述
     */
    private String buildDiscountDetail(BigDecimal siteCoupon) {
        List<String> parts = new ArrayList<>();
        if (siteCoupon != null && siteCoupon.compareTo(BigDecimal.ZERO) > 0) {
            parts.add("平台券:" + siteCoupon.toPlainString());
        }
        return String.join(";", parts);
    }

    /**
     * 将客户端来源编码转换为中文展示文案
     *
     * @param clientType 客户端类型编码
     * @return 中文来源名称
     */
    private String formatClientType(String clientType) {
        if (StringUtils.isEmpty(clientType)) {
            return "";
        }
        return switch (clientType) {
            case "H5" -> "移动端";
            case "PC" -> "PC端";
            case "WECHAT_MP" -> "小程序";
            case "APP" -> "移动应用端";
            case "UNKNOWN" -> "未知";
            default -> clientType;
        };
    }

    /**
     * 为商品销售汇总查询附加排序规则
     *
     * @param qw    查询包装器
     * @param param 查询参数
     */
    private void applyGoodsSummarySort(QueryWrapper<GoodsSalesSummaryReportVO> qw, SalesReportQueryParam param) {
        if (SORT_NUM.equalsIgnoreCase(param.getSortType())) {
            qw.orderByDesc("salesNum");
        } else {
            qw.orderByDesc("salesAmount");
        }
    }

    /**
     * 补齐单行商品销售汇总的净销、均价与占比指标
     *
     * @param row            商品销售汇总行
     * @param totalNetAmount 周期总净销售金额
     */
    private void fillGoodsSummaryMetrics(GoodsSalesSummaryReportVO row, BigDecimal totalNetAmount) {
        long salesNum = nullSafeLong(row.getSalesNum());
        BigDecimal salesAmount = nullSafeDecimal(row.getSalesAmount());
        long refundNum = nullSafeLong(row.getRefundNum());
        BigDecimal refundAmount = nullSafeDecimal(row.getRefundAmount());
        BigDecimal discountAmount = nullSafeDecimal(row.getDiscountAmount());
        BigDecimal netAmount = CurrencyUtil.subDecimal(salesAmount, refundAmount);

        row.setSalesNum(salesNum);
        row.setSalesAmount(salesAmount);
        row.setRefundNum(refundNum);
        row.setRefundAmount(refundAmount);
        row.setDiscountAmount(discountAmount);
        row.setNetNum(Math.max(0L, salesNum - refundNum));
        row.setNetAmount(netAmount);
        row.setNetAmountPercent(calcPercent(netAmount, totalNetAmount));
        row.setAvgPrice(salesNum == 0
                ? BigDecimal.ZERO
                : CurrencyUtil.divDecimal(salesAmount, BigDecimal.valueOf(salesNum), 2, RoundingMode.HALF_UP));
        row.setSalePriceAmount(CurrencyUtil.addMoney(salesAmount, discountAmount));
    }

    /**
     * 批量回填店铺业绩报表的最新店铺名称
     *
     * @param list 店铺业绩报表列表
     */
    private void fillStoreName(List<StorePerformanceReportVO> list) {
        if (list == null || list.isEmpty()) {
            return;
        }
        Map<String, String> nameMap = loadStoreNameMap(list.stream()
                .map(StorePerformanceReportVO::getStoreId)
                .collect(Collectors.toList()));
        for (StorePerformanceReportVO vo : list) {
            if (vo.getStoreId() == null) {
                continue;
            }
            String currentName = nameMap.get(vo.getStoreId());
            if (StringUtils.isNotEmpty(currentName)) {
                vo.setStoreName(currentName);
            }
        }
    }

    /**
     * 批量回填商品同比环比报表的最新店铺名称
     *
     * @param list 商品同比环比报表列表
     */
    private void fillGoodsComparisonStoreName(List<GoodsComparisonReportVO> list) {
        if (list == null || list.isEmpty()) {
            return;
        }
        Map<String, String> nameMap = loadStoreNameMap(list.stream()
                .map(GoodsComparisonReportVO::getStoreId)
                .collect(Collectors.toList()));
        for (GoodsComparisonReportVO vo : list) {
            if (vo.getStoreId() == null) {
                continue;
            }
            String currentName = nameMap.get(vo.getStoreId());
            if (StringUtils.isNotEmpty(currentName)) {
                vo.setStoreName(currentName);
            }
        }
    }

    /**
     * 按店铺 ID 集合批量查询店铺名称映射
     *
     * @param storeIds 店铺 ID 列表
     * @return 店铺 ID 到店铺名称的映射
     */
    private Map<String, String> loadStoreNameMap(List<String> storeIds) {
        List<String> ids = storeIds == null ? List.of() : storeIds.stream()
                .filter(Objects::nonNull)
                .distinct()
                .collect(Collectors.toList());
        if (ids.isEmpty()) {
            return Map.of();
        }
        Map<String, String> nameMap = new HashMap<>();
        List<Store> stores = storeService.listByIds(ids);
        if (stores != null) {
            for (Store store : stores) {
                nameMap.put(store.getId(), store.getStoreName());
            }
        }
        return nameMap;
    }

    /**
     * 将数据行列表批量写入 Excel 工作表
     *
     * @param writer Excel 写入器
     * @param rows   数据行列表
     */
    private void writeRows(cn.hutool.poi.excel.ExcelWriter writer, List<List<Object>> rows) {
        if (rows != null && !rows.isEmpty()) {
            writer.write(rows, false);
        }
    }

    /**
     * 金额空值兜底为 0
     *
     * @param value 原始金额
     * @return 非空金额
     */
    private BigDecimal nullSafeDecimal(BigDecimal value) {
        return value == null ? BigDecimal.ZERO : value;
    }

    /**
     * 长整型空值兜底为 0
     *
     * @param value 原始数值
     * @return 非空长整型数值
     */
    private long nullSafeLong(Long value) {
        return value == null ? 0L : value;
    }
}
