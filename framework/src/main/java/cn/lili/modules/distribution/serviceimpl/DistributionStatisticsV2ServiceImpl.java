package cn.lili.modules.distribution.serviceimpl;

import cn.hutool.core.collection.CollUtil;
import cn.hutool.core.date.DateUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.distribution.entity.dos.Distribution;
import cn.lili.modules.distribution.entity.dto.DistributionStatisticsQueryParams;
import cn.lili.modules.distribution.entity.enums.DistributionOrderStatusEnum;
import cn.lili.modules.distribution.entity.enums.DistributionStatusEnum;
import cn.lili.modules.distribution.entity.vos.DistributionBehaviorDataVO;
import cn.lili.modules.distribution.entity.vos.DistributionGoodsDataVO;
import cn.lili.modules.distribution.entity.vos.DistributionOverviewV2VO;
import cn.lili.modules.distribution.mapper.DistributionMapper;
import cn.lili.modules.distribution.mapper.DistributionStatisticsV2Mapper;
import cn.lili.modules.distribution.service.DistributionStatisticsV2Service;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.service.MemberService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * 分销统计V2服务实现
 *
 * @author pikachu
 */
@Service
@RequiredArgsConstructor
public class DistributionStatisticsV2ServiceImpl implements DistributionStatisticsV2Service {

    /** 分销员数据访问层 */
    private final DistributionMapper distributionMapper;

    /** 分销统计V2聚合数据访问层 */
    private final DistributionStatisticsV2Mapper statisticsV2Mapper;

    /** 会员服务 */
    private final MemberService memberService;

    @Override
    public DistributionOverviewV2VO overview(DistributionStatisticsQueryParams params) {
        Date todayStart = DateUtil.beginOfDay(new Date());
        Date todayEnd = DateUtil.endOfDay(new Date());
        String passStatus = DistributionStatusEnum.PASS.name();
        String refundStatus = DistributionOrderStatusEnum.REFUND.name();

        DistributionOverviewV2VO vo = new DistributionOverviewV2VO();
        // 分销员总数与下级分销员数（含今日新增）
        vo.setTotalDistributorCount(zeroIfNull(statisticsV2Mapper.countDistributors(passStatus, null, null)));
        vo.setTotalSubDistributorCount(zeroIfNull(statisticsV2Mapper.countSubDistributors(null, null)));
        vo.setTodayNewDistributorCount(zeroIfNull(statisticsV2Mapper.countDistributors(passStatus, todayStart, todayEnd)));
        vo.setTodayNewSubDistributorCount(zeroIfNull(statisticsV2Mapper.countSubDistributors(todayStart, todayEnd)));

        // 累计与今日净佣金（SQL 聚合，扣除售后退回部分）
        vo.setTotalCommissionAmount(zeroIfNull(statisticsV2Mapper.sumNetCommission(refundStatus, null, null)));
        vo.setTodayCommissionAmount(zeroIfNull(statisticsV2Mapper.sumNetCommission(refundStatus, todayStart, todayEnd)));

        // 累计与今日销售额及成交客户数
        Map<String, Object> totalSales = statisticsV2Mapper.selectOrderSalesOverview(refundStatus, null, null);
        vo.setTotalSalesAmount(toBigDecimal(totalSales == null ? null : totalSales.get("salesAmount")));
        vo.setTotalPaidCustomerCount(toLong(totalSales == null ? null : totalSales.get("paidCustomerCount")));

        Map<String, Object> todaySales = statisticsV2Mapper.selectOrderSalesOverview(refundStatus, todayStart, todayEnd);
        vo.setTodaySalesAmount(toBigDecimal(todaySales == null ? null : todaySales.get("salesAmount")));
        vo.setTodayPaidCustomerCount(toLong(todaySales == null ? null : todaySales.get("paidCustomerCount")));

        vo.setTotalShareVisitorCount(zeroIfNull(statisticsV2Mapper.countTotalShareVisits()));
        return vo;
    }

    @Override
    public IPage<DistributionBehaviorDataVO> behaviorDataPage(DistributionStatisticsQueryParams params, PageVO page) {
        LambdaQueryWrapper<Distribution> wrapper = new LambdaQueryWrapper<Distribution>()
                .eq(Distribution::getDistributionStatus, DistributionStatusEnum.PASS.name());
        if (params != null && CharSequenceUtil.isNotBlank(params.getDistributionId())) {
            wrapper.eq(Distribution::getId, params.getDistributionId());
        }
        IPage<Distribution> distributionPage = distributionMapper.selectPage(PageUtil.initPage(page), wrapper);
        Page<DistributionBehaviorDataVO> result = new Page<>(distributionPage.getCurrent(), distributionPage.getSize(), distributionPage.getTotal());
        List<Distribution> distributions = distributionPage.getRecords();
        if (CollUtil.isEmpty(distributions)) {
            result.setRecords(Collections.emptyList());
            return result;
        }

        Date startTime = params == null ? null : params.getStartTime();
        Date endTime = params == null ? null : params.getEndTime();
        List<String> distributionIds = distributions.stream().map(Distribution::getId).filter(Objects::nonNull).toList();
        List<String> memberIds = distributions.stream().map(Distribution::getMemberId).filter(Objects::nonNull).distinct().toList();

        // 批量聚合当前页分销员的分享、访问与会员基础信息，避免 N+1 查询
        Map<String, Map<String, Object>> shareMap = indexByKey(
                statisticsV2Mapper.aggregateShareByDistributions(distributionIds, startTime, endTime), "distributionId");
        Map<String, Map<String, Object>> visitMap = indexByKey(
                statisticsV2Mapper.aggregateVisitByDistributions(distributionIds, startTime, endTime), "distributionId");
        Map<String, Member> memberMap = CollUtil.isEmpty(memberIds)
                ? Collections.emptyMap()
                : memberService.listByIds(memberIds).stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(Member::getId, Function.identity(), (a, b) -> a));

        result.setRecords(distributions.stream()
                .map(d -> toBehaviorVO(d, shareMap.get(d.getId()), visitMap.get(d.getId()), memberMap.get(d.getMemberId())))
                .collect(Collectors.toList()));
        return result;
    }

    @Override
    public IPage<DistributionGoodsDataVO> goodsDataPage(DistributionStatisticsQueryParams params, PageVO page) {
        String goodsId = params == null ? null : params.getGoodsId();
        Date startTime = params == null ? null : params.getStartTime();
        Date endTime = params == null ? null : params.getEndTime();

        IPage<DistributionGoodsDataVO> result = statisticsV2Mapper.selectGoodsSharePage(
                PageUtil.initPage(page), goodsId, startTime, endTime);
        List<DistributionGoodsDataVO> records = result.getRecords();
        if (CollUtil.isEmpty(records)) {
            return result;
        }

        List<String> goodsIds = records.stream().map(DistributionGoodsDataVO::getGoodsId).filter(Objects::nonNull).toList();
        if (CollUtil.isEmpty(goodsIds)) {
            return result;
        }

        // 仅对当前页商品批量聚合访问人数与订单成交/佣金指标
        Map<String, Map<String, Object>> visitMap = indexByKey(
                statisticsV2Mapper.aggregateVisitByGoodsIds(goodsIds, startTime, endTime), "goodsId");
        Map<String, Map<String, Object>> orderMap = indexByKey(
                statisticsV2Mapper.aggregateOrderMetricsByGoodsIds(
                        goodsIds, DistributionOrderStatusEnum.REFUND.name(), startTime, endTime),
                "goodsId");

        for (DistributionGoodsDataVO item : records) {
            fillGoodsMetrics(item, visitMap.get(item.getGoodsId()), orderMap.get(item.getGoodsId()));
        }
        return result;
    }

    /**
     * 将分销员实体及批量聚合结果组装为行为统计 VO。
     *
     * @param distribution 分销员实体
     * @param shareMetrics 分享聚合结果（可为空）
     * @param visitMetrics 访问聚合结果（可为空）
     * @param member       会员基础信息（可为空）
     * @return 行为统计 VO
     */
    private DistributionBehaviorDataVO toBehaviorVO(Distribution distribution,
                                                    Map<String, Object> shareMetrics,
                                                    Map<String, Object> visitMetrics,
                                                    Member member) {
        DistributionBehaviorDataVO vo = new DistributionBehaviorDataVO();
        vo.setDistributionId(distribution.getId());
        vo.setMemberId(distribution.getMemberId());
        vo.setNewSalesAmount(zeroIfNull(distribution.getValidSalesAmount()));
        vo.setNewCustomerCount(distribution.getValidCustomerCount() == null ? 0L : distribution.getValidCustomerCount().longValue());
        vo.setNewInviteCount(distribution.getInviteCount() == null ? 0L : distribution.getInviteCount().longValue());
        vo.setShareCount(toLong(shareMetrics == null ? null : shareMetrics.get("shareCount")));
        vo.setSharedGoodsCount(toLong(shareMetrics == null ? null : shareMetrics.get("sharedGoodsCount")));
        vo.setShareVisitorCount(toLong(visitMetrics == null ? null : visitMetrics.get("shareVisitorCount")));
        vo.setShareVisitCount(toLong(visitMetrics == null ? null : visitMetrics.get("shareVisitCount")));
        if (member != null) {
            vo.setNickname(member.getNickName());
            vo.setMobile(member.getMobile());
        }
        return vo;
    }

    /**
     * 回填商品统计行的访问人数、成交金额、支出佣金及访问转化率。
     *
     * @param item         商品统计 VO
     * @param visitMetrics 访问聚合结果（可为空）
     * @param orderMetrics 订单聚合结果（可为空）
     */
    private void fillGoodsMetrics(DistributionGoodsDataVO item,
                                  Map<String, Object> visitMetrics,
                                  Map<String, Object> orderMetrics) {
        long visitors = toLong(visitMetrics == null ? null : visitMetrics.get("visitVisitorCount"));
        long paidBuyers = toLong(orderMetrics == null ? null : orderMetrics.get("paidBuyerCount"));
        item.setShareCount(zeroIfNull(item.getShareCount()));
        item.setShareDistributorCount(zeroIfNull(item.getShareDistributorCount()));
        item.setVisitVisitorCount(visitors);
        item.setDealAmount(toBigDecimal(orderMetrics == null ? null : orderMetrics.get("dealAmount")));
        item.setCommissionAmount(toBigDecimal(orderMetrics == null ? null : orderMetrics.get("commissionAmount")));
        if (CharSequenceUtil.isBlank(item.getGoodsName()) && orderMetrics != null && orderMetrics.get("goodsName") != null) {
            item.setGoodsName(String.valueOf(orderMetrics.get("goodsName")));
        }
        if (visitors <= 0L || paidBuyers <= 0L) {
            item.setVisitConversionRate(BigDecimal.ZERO);
        } else {
            item.setVisitConversionRate(BigDecimal.valueOf(paidBuyers)
                    .divide(BigDecimal.valueOf(visitors), 4, RoundingMode.HALF_UP));
        }
    }

    /**
     * 将聚合结果行列表按指定键建立索引映射。
     *
     * @param rows    聚合结果行列表
     * @param keyName 分组键列名
     * @return 分组键到结果行的映射
     */
    private Map<String, Map<String, Object>> indexByKey(List<Map<String, Object>> rows, String keyName) {
        if (CollUtil.isEmpty(rows)) {
            return Collections.emptyMap();
        }
        Map<String, Map<String, Object>> indexed = new HashMap<>(rows.size());
        for (Map<String, Object> row : rows) {
            if (row == null) {
                continue;
            }
            Object key = row.get(keyName);
            if (key != null) {
                indexed.put(String.valueOf(key), row);
            }
        }
        return indexed;
    }

    /**
     * 空值安全转换为 0L。
     *
     * @param value 可空长整型
     * @return 非空长整型
     */
    private long zeroIfNull(Long value) {
        return value == null ? 0L : value;
    }

    /**
     * 空值安全转换为 BigDecimal.ZERO。
     *
     * @param value 可空金额
     * @return 非空金额
     */
    private BigDecimal zeroIfNull(BigDecimal value) {
        return value == null ? BigDecimal.ZERO : value;
    }

    /**
     * 将数据库聚合列值安全转换为长整型。
     *
     * @param value 聚合列值
     * @return 长整型数值，空值返回 0L
     */
    private long toLong(Object value) {
        if (value == null) {
            return 0L;
        }
        if (value instanceof Number number) {
            return number.longValue();
        }
        return Long.parseLong(value.toString());
    }

    /**
     * 将数据库聚合列值安全转换为金额。
     *
     * @param value 聚合列值
     * @return 金额数值，空值返回 BigDecimal.ZERO
     */
    private BigDecimal toBigDecimal(Object value) {
        if (value == null) {
            return BigDecimal.ZERO;
        }
        if (value instanceof BigDecimal decimal) {
            return decimal;
        }
        if (value instanceof Number number) {
            return BigDecimal.valueOf(number.doubleValue());
        }
        return new BigDecimal(value.toString());
    }
}
