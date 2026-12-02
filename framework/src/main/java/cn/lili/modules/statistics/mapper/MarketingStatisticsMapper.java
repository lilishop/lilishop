package cn.lili.modules.statistics.mapper;

import org.apache.ibatis.annotations.Mapper;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Select;

import java.util.Date;
import java.util.List;
import java.util.Map;

/**
 * 营销概况只读统计数据访问层。
 * <p>
 * 直接在数据库端聚合各类进行中促销活动数、满额子类型分布及优惠券发放/领取/使用汇总，
 * 避免依赖促销业务服务与全表拉取到内存统计。
 * </p>
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Mapper
public interface MarketingStatisticsMapper {

    /**
     * 一次查询统计各类促销活动当前进行中的数量。
     *
     * @param now 当前时间
     * @return 包含 couponActiveNum、seckillActiveNum、pintuanActiveNum、fullDiscountActiveNum、kanjiaActiveNum、pointsGoodsActiveNum 的映射
     */
    @Select("SELECT "
            + "(SELECT COUNT(0) FROM li_coupon WHERE delete_flag = 0 AND start_time <= #{now} AND (end_time IS NULL OR end_time >= #{now})) AS couponActiveNum, "
            + "(SELECT COUNT(0) FROM li_seckill WHERE delete_flag = 0 AND start_time <= #{now} AND (end_time IS NULL OR end_time >= #{now})) AS seckillActiveNum, "
            + "(SELECT COUNT(0) FROM li_pintuan WHERE delete_flag = 0 AND start_time <= #{now} AND (end_time IS NULL OR end_time >= #{now})) AS pintuanActiveNum, "
            + "(SELECT COUNT(0) FROM li_full_discount WHERE delete_flag = 0 AND start_time <= #{now} AND (end_time IS NULL OR end_time >= #{now})) AS fullDiscountActiveNum, "
            + "(SELECT COUNT(0) FROM li_kanjia_activity_goods WHERE delete_flag = 0 AND start_time <= #{now} AND (end_time IS NULL OR end_time >= #{now})) AS kanjiaActiveNum, "
            + "(SELECT COUNT(0) FROM li_points_goods WHERE delete_flag = 0 AND start_time <= #{now} AND (end_time IS NULL OR end_time >= #{now})) AS pointsGoodsActiveNum")
    Map<String, Object> selectActivePromotionCounts(@Param("now") Date now);

    /**
     * 按活动子类型（activity_type）分组统计当前进行中的满额活动数量。
     *
     * @param now 当前时间
     * @return 每项包含 activityType 与 cnt
     */
    @Select("SELECT activity_type AS activityType, COUNT(0) AS cnt "
            + "FROM li_full_discount "
            + "WHERE delete_flag = 0 AND activity_type IS NOT NULL "
            + "AND start_time <= #{now} AND (end_time IS NULL OR end_time >= #{now}) "
            + "GROUP BY activity_type")
    List<Map<String, Object>> countActiveFullDiscountGroupByType(@Param("now") Date now);

    /**
     * 汇总未删除优惠券的发放、领取与核销总数。
     *
     * @return 包含 publishNum、receivedNum、usedNum 的映射
     */
    @Select("SELECT COALESCE(SUM(publish_num), 0) AS publishNum, "
            + "COALESCE(SUM(received_num), 0) AS receivedNum, "
            + "COALESCE(SUM(used_num), 0) AS usedNum "
            + "FROM li_coupon WHERE delete_flag = 0")
    Map<String, Object> selectCouponTotals();
}
