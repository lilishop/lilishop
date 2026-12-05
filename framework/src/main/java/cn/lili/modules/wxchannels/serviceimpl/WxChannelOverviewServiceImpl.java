package cn.lili.modules.wxchannels.serviceimpl;

import cn.hutool.core.date.DateUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.modules.wxchannels.entity.dos.WxChannelOrder;
import cn.lili.modules.wxchannels.entity.dos.WxChannelRefund;
import cn.lili.modules.wxchannels.entity.vo.WxChannelOverviewDailyVO;
import cn.lili.modules.wxchannels.entity.vo.WxChannelOverviewSummaryVO;
import cn.lili.modules.wxchannels.service.WxChannelOverviewService;
import cn.lili.modules.wxchannels.service.WxChannelOrderService;
import cn.lili.modules.wxchannels.service.WxChannelRefundService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import jakarta.servlet.ServletOutputStream;
import jakarta.servlet.http.HttpServletResponse;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.apache.poi.ss.usermodel.Row;
import org.apache.poi.ss.usermodel.Sheet;
import org.apache.poi.xssf.usermodel.XSSFWorkbook;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.net.URLEncoder;
import java.time.LocalDate;
import java.time.ZoneId;
import java.util.*;
import java.util.stream.Collectors;

/**
 * 视频号小店经营概览与日报导出业务实现
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class WxChannelOverviewServiceImpl implements WxChannelOverviewService {

    /** 视频号订单服务 */
    private final WxChannelOrderService orderService;
    /** 视频号退单服务 */
    private final WxChannelRefundService refundService;

    @Override
    public WxChannelOverviewSummaryVO summary(Long startTime, Long endTime) {
        DateRange range = rangeOrDefault(startTime, endTime);
        List<WxChannelOrder> orders = orderService.list(rangeWrapper(range));
        List<WxChannelRefund> refunds = refundService.list(rangeRefundWrapper(range));
        WxChannelOverviewSummaryVO vo = new WxChannelOverviewSummaryVO();
        vo.setTotalSales(sum(orders, null));
        vo.setLiveSales(sum(orders, "LIVE"));
        vo.setWindowSales(sum(orders, "WINDOW"));
        vo.setTotalRefund(sumRefund(refunds, null));
        vo.setLiveRefund(sumRefund(refunds, "LIVE"));
        vo.setWindowRefund(sumRefund(refunds, "WINDOW"));
        return vo;
    }

    @Override
    public List<WxChannelOverviewDailyVO> daily(Long startTime, Long endTime) {
        DateRange range = rangeOrDefault(startTime, endTime);
        List<WxChannelOrder> orders = orderService.list(rangeWrapper(range));
        List<WxChannelRefund> refunds = refundService.list(rangeRefundWrapper(range));
        Map<String, List<WxChannelOrder>> orderGroup = orders.stream().collect(Collectors.groupingBy(this::dayKey));
        Map<String, List<WxChannelRefund>> refundGroup = refunds.stream().collect(Collectors.groupingBy(this::dayKeyRefund));
        List<String> days = enumerateDays(range.start, range.end);
        List<WxChannelOverviewDailyVO> list = new ArrayList<>();
        for (String d : days) {
            WxChannelOverviewDailyVO vo = new WxChannelOverviewDailyVO();
            vo.setDate(d);
            vo.setTotalSales(sum(orderGroup.get(d), null));
            vo.setLiveSales(sum(orderGroup.get(d), "LIVE"));
            vo.setWindowSales(sum(orderGroup.get(d), "WINDOW"));
            vo.setTotalRefund(sumRefund(refundGroup.get(d), null));
            vo.setLiveRefund(sumRefund(refundGroup.get(d), "LIVE"));
            vo.setWindowRefund(sumRefund(refundGroup.get(d), "WINDOW"));
            list.add(vo);
        }
        list.sort(Comparator.comparing(WxChannelOverviewDailyVO::getDate).reversed());
        return list;
    }

    @Override
    public void export(HttpServletResponse response, Long startTime, Long endTime) {
        List<WxChannelOverviewDailyVO> list = daily(startTime, endTime);
        XSSFWorkbook workbook = new XSSFWorkbook();
        Sheet sheet = workbook.createSheet("视频号日报");
        Row header = sheet.createRow(0);
        String[] headers = {"日期", "视频号总销售额", "直播间销售额", "橱窗销售额", "视频号退货金额", "直播间退货金额", "橱窗退货金额"};
        for (int i = 0; i < headers.length; i++) {
            header.createCell(i).setCellValue(headers[i]);
        }
        for (int i = 0; i < list.size(); i++) {
            WxChannelOverviewDailyVO vo = list.get(i);
            Row row = sheet.createRow(i + 1);
            row.createCell(0).setCellValue(vo.getDate());
            row.createCell(1).setCellValue(opt(vo.getTotalSales()));
            row.createCell(2).setCellValue(opt(vo.getLiveSales()));
            row.createCell(3).setCellValue(opt(vo.getWindowSales()));
            row.createCell(4).setCellValue(opt(vo.getTotalRefund()));
            row.createCell(5).setCellValue(opt(vo.getLiveRefund()));
            row.createCell(6).setCellValue(opt(vo.getWindowRefund()));
        }
        try {
            String fileName = URLEncoder.encode("视频号报表", "UTF-8");
            response.setContentType("application/vnd.ms-excel;charset=UTF-8");
            response.setHeader("Content-Disposition", "attachment;filename=" + fileName + ".xlsx");
            ServletOutputStream out = response.getOutputStream();
            workbook.write(out);
        } catch (Exception e) {
            log.error("导出视频号经营概览报表失败, startTime={}, endTime={}", startTime, endTime, e);
        } finally {
            try {
                workbook.close();
            } catch (Exception e) {
                log.warn("关闭视频号经营概览报表工作簿失败", e);
            }
        }
    }

    /**
     * 将金额安全转换为 Excel 单元格数值，空值按 0 处理。
     *
     * @param v 金额
     * @return 数值
     */
    private double opt(BigDecimal v) {
        return v == null ? 0d : v.doubleValue();
    }

    /**
     * 构建视频号订单时间区间查询条件（过滤逻辑删除数据）。
     *
     * @param range 时间区间
     * @return 订单查询条件
     */
    private LambdaQueryWrapper<WxChannelOrder> rangeWrapper(DateRange range) {
        LambdaQueryWrapper<WxChannelOrder> wrapper = new LambdaQueryWrapper<>();
        wrapper.between(WxChannelOrder::getCreateTime, range.start, range.end);
        wrapper.eq(WxChannelOrder::getDeleteFlag, false);
        return wrapper;
    }

    /**
     * 构建视频号退单时间区间查询条件（过滤逻辑删除数据）。
     *
     * @param range 时间区间
     * @return 退单查询条件
     */
    private LambdaQueryWrapper<WxChannelRefund> rangeRefundWrapper(DateRange range) {
        LambdaQueryWrapper<WxChannelRefund> wrapper = new LambdaQueryWrapper<>();
        wrapper.between(WxChannelRefund::getCreateTime, range.start, range.end);
        wrapper.eq(WxChannelRefund::getDeleteFlag, false);
        return wrapper;
    }

    /**
     * 按场景汇总订单销售额；场景为空时汇总全部订单。
     *
     * @param src   订单列表
     * @param scene 场景标识（LIVE/WINDOW），为空表示全部
     * @return 订单金额合计
     */
    private BigDecimal sum(List<WxChannelOrder> src, String scene) {
        if (src == null || src.isEmpty()) {
            return BigDecimal.ZERO;
        }
        return src.stream().filter(o -> CharSequenceUtil.isEmpty(scene) || CharSequenceUtil.equals(scene, o.getScene()))
                .map(WxChannelOrder::getAmount).filter(Objects::nonNull).reduce(BigDecimal.ZERO, BigDecimal::add);
    }

    /**
     * 按场景汇总退单金额；场景为空时汇总全部退单。
     *
     * @param src   退单列表
     * @param scene 场景标识（LIVE/WINDOW），为空表示全部
     * @return 退单金额合计
     */
    private BigDecimal sumRefund(List<WxChannelRefund> src, String scene) {
        if (src == null || src.isEmpty()) {
            return BigDecimal.ZERO;
        }
        return src.stream().filter(o -> CharSequenceUtil.isEmpty(scene) || CharSequenceUtil.equals(scene, o.getScene()))
                .map(WxChannelRefund::getAmount).filter(Objects::nonNull).reduce(BigDecimal.ZERO, BigDecimal::add);
    }

    /**
     * 提取订单创建时间对应的日期键（yyyy-MM-dd）。
     *
     * @param o 视频号订单
     * @return 日期字符串
     */
    private String dayKey(WxChannelOrder o) {
        return DateUtil.formatDate(o.getCreateTime());
    }

    /**
     * 提取退单创建时间对应的日期键（yyyy-MM-dd）。
     *
     * @param o 视频号退单
     * @return 日期字符串
     */
    private String dayKeyRefund(WxChannelRefund o) {
        return DateUtil.formatDate(o.getCreateTime());
    }

    /**
     * 枚举起止时间覆盖的所有自然日列表（含首尾）。
     *
     * @param start 开始时间
     * @param end   结束时间
     * @return 日期字符串列表（yyyy-MM-dd）
     */
    private List<String> enumerateDays(Date start, Date end) {
        LocalDate s = start.toInstant().atZone(ZoneId.systemDefault()).toLocalDate();
        LocalDate e = end.toInstant().atZone(ZoneId.systemDefault()).toLocalDate();
        List<String> res = new ArrayList<>();
        for (LocalDate d = s; !d.isAfter(e); d = d.plusDays(1)) {
            res.add(d.toString());
        }
        return res;
    }

    /**
     * 解析查询时间范围并对齐至起始日 00:00:00 与结束日 23:59:59.999；未传时默认近 7 天。
     *
     * @param startTime 开始时间戳（毫秒），可空
     * @param endTime   结束时间戳（毫秒），可空
     * @return 对齐后的时间区间
     */
    private DateRange rangeOrDefault(Long startTime, Long endTime) {
        Date end = endTime == null ? new Date() : new Date(endTime);
        Calendar cal = Calendar.getInstance();
        cal.setTime(end);
        cal.add(Calendar.DAY_OF_MONTH, -6);
        Date start = startTime == null ? Date.from(cal.toInstant()) : new Date(startTime);
        Calendar c = Calendar.getInstance();
        c.setTime(end);
        c.set(Calendar.HOUR_OF_DAY, 23);
        c.set(Calendar.MINUTE, 59);
        c.set(Calendar.SECOND, 59);
        c.set(Calendar.MILLISECOND, 999);
        end = c.getTime();
        Calendar s = Calendar.getInstance();
        s.setTime(start);
        s.set(Calendar.HOUR_OF_DAY, 0);
        s.set(Calendar.MINUTE, 0);
        s.set(Calendar.SECOND, 0);
        s.set(Calendar.MILLISECOND, 0);
        start = s.getTime();
        return new DateRange(start, end);
    }

    /**
     * 查询时间闭区间封装。
     */
    private static class DateRange {
        final Date start;
        final Date end;
        DateRange(Date s, Date e) { this.start = s; this.end = e; }
    }
}
