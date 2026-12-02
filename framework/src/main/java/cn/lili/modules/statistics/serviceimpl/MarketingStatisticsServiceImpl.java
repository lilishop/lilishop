package cn.lili.modules.statistics.serviceimpl;

import cn.lili.modules.promotion.entity.enums.FullDiscountTypeEnum;
import cn.lili.modules.statistics.entity.dto.StatisticsQueryParam;
import cn.lili.modules.statistics.entity.vo.MarketingOverviewVO;
import cn.lili.modules.statistics.mapper.MarketingStatisticsMapper;
import cn.lili.modules.statistics.service.MarketingStatisticsService;
import cn.lili.modules.statistics.service.OrderStatisticsService;
import cn.lili.modules.statistics.util.StatisticsDateUtil;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * 营销概况统计业务层实现
 *
 * @author Bulbasaur
 * @since 2026/07/17
 */
@Service
@RequiredArgsConstructor
public class MarketingStatisticsServiceImpl implements MarketingStatisticsService {

    /** 营销概况只读统计数据访问层 */
    private final MarketingStatisticsMapper marketingStatisticsMapper;

    /** 订单统计服务 */
    private final OrderStatisticsService orderStatisticsService;

    @Override
    public MarketingOverviewVO overview(StatisticsQueryParam statisticsQueryParam) {
        Date now = new Date();
        MarketingOverviewVO vo = new MarketingOverviewVO();

        // 1. 一次查询统计各类促销活动当前进行中的数量
        Map<String, Object> activeCounts = marketingStatisticsMapper.selectActivePromotionCounts(now);
        vo.setCouponActiveNum(toLong(activeCounts, "couponActiveNum"));
        vo.setSeckillActiveNum(toLong(activeCounts, "seckillActiveNum"));
        vo.setPintuanActiveNum(toLong(activeCounts, "pintuanActiveNum"));
        vo.setFullDiscountActiveNum(toLong(activeCounts, "fullDiscountActiveNum"));
        vo.setKanjiaActiveNum(toLong(activeCounts, "kanjiaActiveNum"));
        vo.setPointsGoodsActiveNum(toLong(activeCounts, "pointsGoodsActiveNum"));

        // 2. 按 activity_type 一次分组统计满额活动子类型（不再兼容历史标志位字段）
        Map<String, Long> fullDiscountByType = indexCountsByType(
                marketingStatisticsMapper.countActiveFullDiscountGroupByType(now));
        vo.setFullMinusActiveNum(fullDiscountByType.getOrDefault(FullDiscountTypeEnum.FULL_MINUS.name(), 0L));
        vo.setFullRateActiveNum(fullDiscountByType.getOrDefault(FullDiscountTypeEnum.FULL_RATE.name(), 0L));
        vo.setFullGiftActiveNum(fullDiscountByType.getOrDefault(FullDiscountTypeEnum.FULL_GIFT.name(), 0L));

        // 3. 数据库端直接汇总优惠券发放/领取/使用总数，避免全表拉取到内存
        Map<String, Object> couponTotals = marketingStatisticsMapper.selectCouponTotals();
        vo.setCouponPublishNum(toLong(couponTotals, "publishNum"));
        vo.setCouponReceivedNum(toLong(couponTotals, "receivedNum"));
        vo.setCouponUsedNum(toLong(couponTotals, "usedNum"));

        // 4. 统计查询时间段内的订单优惠总额
        Date[] dates = StatisticsDateUtil.getDateArray(statisticsQueryParam);
        BigDecimal discount = orderStatisticsService.getDiscountPrice(dates);
        vo.setDiscountAmount(discount == null ? BigDecimal.ZERO : discount);
        return vo;
    }

    /**
     * 将满额活动子类型分组统计结果转为类型编码到数量的映射。
     *
     * @param rows 分组聚合结果列表
     * @return 子类型到数量的映射
     */
    private Map<String, Long> indexCountsByType(List<Map<String, Object>> rows) {
        Map<String, Long> result = new HashMap<>();
        if (rows == null) {
            return result;
        }
        for (Map<String, Object> row : rows) {
            if (row == null || row.get("activityType") == null) {
                continue;
            }
            result.put(String.valueOf(row.get("activityType")), toLong(row, "cnt"));
        }
        return result;
    }

    /**
     * 从聚合结果映射中安全读取长整型数值，缺失或空值返回 0L。
     *
     * @param row 聚合结果映射
     * @param key 列名
     * @return 长整型数值
     */
    private long toLong(Map<String, Object> row, String key) {
        if (row == null) {
            return 0L;
        }
        Object value = row.get(key);
        if (value == null) {
            return 0L;
        }
        if (value instanceof Number number) {
            return number.longValue();
        }
        return Long.parseLong(value.toString());
    }
}
