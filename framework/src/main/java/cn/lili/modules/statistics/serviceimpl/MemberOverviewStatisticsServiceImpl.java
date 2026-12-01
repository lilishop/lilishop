package cn.lili.modules.statistics.serviceimpl;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.StringUtils;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.statistics.entity.dto.StatisticsQueryParam;
import cn.lili.modules.statistics.entity.vo.MemberAnalysisVO;
import cn.lili.modules.statistics.entity.vo.MemberGenderDistributionVO;
import cn.lili.modules.statistics.entity.vo.MemberNewTrendVO;
import cn.lili.modules.statistics.entity.vo.MemberOverviewVO;
import cn.lili.modules.statistics.entity.vo.MemberRegionDistributionVO;
import cn.lili.modules.statistics.entity.vo.OverViewMetricVO;
import cn.lili.modules.statistics.mapper.MemberOverviewStatisticsMapper;
import cn.lili.modules.statistics.mapper.MemberStatisticsMapper;
import cn.lili.modules.statistics.service.MemberOverviewStatisticsService;
import cn.lili.modules.statistics.service.MemberStatisticsService;
import cn.lili.modules.statistics.util.StatisticsDateUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Calendar;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * 会员概况与客户分析统计业务层实现
 *
 * @author Bulbasaur
 * @since 2026/07/17
 */
@Service
@RequiredArgsConstructor
public class MemberOverviewStatisticsServiceImpl implements MemberOverviewStatisticsService {

    /** 会员概况统计数据访问层 */
    private final MemberOverviewStatisticsMapper memberOverviewStatisticsMapper;
    /** 会员统计服务 */
    private final MemberStatisticsService memberStatisticsService;
    /** 会员统计数据访问层 */
    private final MemberStatisticsMapper memberStatisticsMapper;

    @Override
    public MemberOverviewVO overview(StatisticsQueryParam param) {
        Date[] dates = StatisticsDateUtil.getDateArray(param);
        Date[] previous = StatisticsDateUtil.getPreviousDateArray(dates);
        PeriodMetrics cur = calc(dates, param.getStoreId());
        PeriodMetrics last = calc(previous, param.getStoreId());

        MemberOverviewVO vo = new MemberOverviewVO();
        vo.setTotalMemberNum(OverViewMetricVO.of(cur.totalMemberNum, last.totalMemberNum));
        vo.setNewMemberNum(OverViewMetricVO.of(cur.newMemberNum, last.newMemberNum));
        vo.setPayMemberNum(OverViewMetricVO.of(cur.payMemberNum, last.payMemberNum));
        vo.setRechargeMemberNum(OverViewMetricVO.of(cur.rechargeMemberNum, last.rechargeMemberNum));
        vo.setPayAmount(OverViewMetricVO.of(cur.payAmount, last.payAmount));
        vo.setPayOrderNum(OverViewMetricVO.of(cur.payOrderNum, last.payOrderNum));
        vo.setCustomerPrice(OverViewMetricVO.of(cur.customerPrice, last.customerPrice));
        return vo;
    }

    @Override
    public List<MemberNewTrendVO> newMemberTrend(StatisticsQueryParam param) {
        Date[] dates = StatisticsDateUtil.getDateArray(param);
        QueryWrapper memberQw = Wrappers.query();
        memberQw.between("create_time", dates[0], dates[1]);
        memberQw.eq("disabled", true);
        memberQw.groupBy("DATE_FORMAT(create_time,'%Y-%m-%d')");
        List<Map<String, Object>> memberGroup = memberStatisticsMapper.groupNewMemberByDay(memberQw);
        Map<String, Long> memberMap = new HashMap<>();
        if (memberGroup != null) {
            for (Map<String, Object> row : memberGroup) {
                if (row.get("day") != null) {
                    memberMap.put(row.get("day").toString(),
                            row.get("num") == null ? 0L : Long.parseLong(row.get("num").toString()));
                }
            }
        }
        List<MemberNewTrendVO> result = new ArrayList<>();
        Calendar calendar = Calendar.getInstance();
        calendar.setTime(dates[0]);
        calendar.set(Calendar.HOUR_OF_DAY, 0);
        calendar.set(Calendar.MINUTE, 0);
        calendar.set(Calendar.SECOND, 0);
        calendar.set(Calendar.MILLISECOND, 0);
        while (!calendar.getTime().after(dates[1])) {
            String key = cn.hutool.core.date.DateUtil.formatDate(calendar.getTime());
            MemberNewTrendVO vo = new MemberNewTrendVO();
            vo.setDate(calendar.getTime());
            vo.setNewlyAdded(memberMap.getOrDefault(key, 0L));
            result.add(vo);
            calendar.add(Calendar.DAY_OF_MONTH, 1);
        }
        return result;
    }

    @Override
    public MemberAnalysisVO analysis(StatisticsQueryParam param) {
        Date[] dates = StatisticsDateUtil.getDateArray(param);
        MemberAnalysisVO vo = new MemberAnalysisVO();
        vo.setActiveMemberNum(memberStatisticsService.activeQuantity(dates[0]));

        QueryWrapper payQw = Wrappers.query();
        payQw.eq("pay_status", PayStatusEnum.PAID.name());
        payQw.between("payment_time", dates[0], dates[1]);
        payQw.eq(StringUtils.isNotEmpty(param.getStoreId()), "store_id", param.getStoreId());
        Map<String, Object> stats = memberOverviewStatisticsMapper.repurchaseStats(payQw);
        long payMembers = stats == null || stats.get("pay_members") == null ? 0L : Long.parseLong(stats.get("pay_members").toString());
        long repurchase = stats == null || stats.get("repurchase_members") == null ? 0L : Long.parseLong(stats.get("repurchase_members").toString());
        if (payMembers > 0) {
            vo.setRepurchaseRate(round2(CurrencyUtil.mul(CurrencyUtil.div(repurchase, payMembers), 100)));
        }

        long newMembers = memberStatisticsService.newlyAdded(dates[0], dates[1]);
        if (payMembers > 0) {
            // 近似：周期内新增且有支付视为新客占比基数用支付会员
            double newRatio = round2(CurrencyUtil.mul(CurrencyUtil.div(Math.min(newMembers, payMembers), payMembers), 100));
            vo.setNewCustomerRatio(newRatio);
            vo.setOldCustomerRatio(round2(CurrencyUtil.sub(100D, newRatio)));
        }
        return vo;
    }

    @Override
    public List<MemberGenderDistributionVO> genderDistribution() {
        QueryWrapper qw = Wrappers.query();
        qw.eq("disabled", true);
        qw.groupBy("sex");
        List<MemberGenderDistributionVO> list = memberOverviewStatisticsMapper.genderDistribution(qw);
        fillProportion(list);
        return list;
    }

    @Override
    public List<MemberRegionDistributionVO> regionDistribution() {
        QueryWrapper qw = Wrappers.query();
        qw.eq("disabled", true);
        qw.groupBy("IFNULL(region,'未知')");
        List<MemberRegionDistributionVO> list = memberOverviewStatisticsMapper.regionDistribution(qw);
        long total = 0L;
        if (list != null) {
            for (MemberRegionDistributionVO item : list) {
                total += item.getNum() == null ? 0L : item.getNum();
            }
            for (MemberRegionDistributionVO item : list) {
                if (total > 0) {
                    item.setProportion(round2(CurrencyUtil.mul(CurrencyUtil.div(item.getNum(), total), 100)));
                }
            }
        }
        return list;
    }

    /**
     * 计算指定时间周期内的会员总数、新增、支付与充值核心指标
     *
     * @param dates   统计起止时间数组
     * @param storeId 店铺 ID（为空时统计全平台）
     * @return 周期会员指标
     */
    private PeriodMetrics calc(Date[] dates, String storeId) {
        PeriodMetrics m = new PeriodMetrics();
        QueryWrapper totalQw = Wrappers.query();
        totalQw.eq("disabled", true);
        totalQw.le("create_time", dates[1]);
        m.totalMemberNum = nullToZero(memberOverviewStatisticsMapper.countMember(totalQw));

        QueryWrapper newQw = Wrappers.query();
        newQw.eq("disabled", true);
        newQw.between("create_time", dates[0], dates[1]);
        m.newMemberNum = nullToZero(memberOverviewStatisticsMapper.countMember(newQw));

        QueryWrapper orderQw = Wrappers.query();
        orderQw.eq("pay_status", PayStatusEnum.PAID.name());
        orderQw.between("payment_time", dates[0], dates[1]);
        orderQw.eq(StringUtils.isNotEmpty(storeId), "store_id", storeId);
        m.payMemberNum = nullToZero(memberOverviewStatisticsMapper.countPayMember(orderQw));
        m.payOrderNum = nullToZero(memberOverviewStatisticsMapper.countPayOrder(orderQw));
        m.payAmount = nullToZero(memberOverviewStatisticsMapper.sumPayAmount(orderQw)).setScale(2, RoundingMode.HALF_UP);

        QueryWrapper rechargeQw = Wrappers.query();
        rechargeQw.eq("pay_status", PayStatusEnum.PAID.name());
        rechargeQw.between("pay_time", dates[0], dates[1]);
        m.rechargeMemberNum = nullToZero(memberOverviewStatisticsMapper.countRechargeMember(rechargeQw));

        if (m.payMemberNum > 0) {
            m.customerPrice = CurrencyUtil.divDecimal(m.payAmount, BigDecimal.valueOf(m.payMemberNum), 2, RoundingMode.HALF_UP);
        } else {
            m.customerPrice = BigDecimal.ZERO;
        }
        return m;
    }

    /**
     * 计算并回填各性别分组的占比百分比
     *
     * @param list 性别分布列表
     */
    private void fillProportion(List<MemberGenderDistributionVO> list) {
        long total = 0L;
        if (list == null) {
            return;
        }
        for (MemberGenderDistributionVO item : list) {
            total += item.getNum() == null ? 0L : item.getNum();
        }
        for (MemberGenderDistributionVO item : list) {
            if (total > 0) {
                item.setProportion(round2(CurrencyUtil.mul(CurrencyUtil.div(item.getNum(), total), 100)));
            }
        }
    }

    /**
     * 对浮点数保留两位小数四舍五入
     *
     * @param v 原始数值
     * @return 保留两位小数结果
     */
    private Double round2(Double v) {
        if (v == null) {
            return 0D;
        }
        return Math.round(v * 100D) / 100D;
    }

    /**
     * 长整型空值兜底为 0
     *
     * @param v 原始数值
     * @return 非空长整型数值
     */
    private Long nullToZero(Long v) {
        return v == null ? 0L : v;
    }

    /**
     * 金额空值兜底为 0
     *
     * @param v 原始金额
     * @return 非空金额
     */
    private BigDecimal nullToZero(BigDecimal v) {
        return v == null ? BigDecimal.ZERO : v;
    }

    /**
     * 周期会员统计聚合中间对象
     */
    private static class PeriodMetrics {
        Long totalMemberNum;
        Long newMemberNum;
        Long payMemberNum;
        Long rechargeMemberNum;
        BigDecimal payAmount;
        Long payOrderNum;
        BigDecimal customerPrice;
    }
}
