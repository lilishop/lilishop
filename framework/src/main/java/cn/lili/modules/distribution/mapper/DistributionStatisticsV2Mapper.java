package cn.lili.modules.distribution.mapper;

import cn.lili.modules.distribution.entity.vos.DistributionGoodsDataVO;
import com.baomidou.mybatisplus.core.metadata.IPage;
import org.apache.ibatis.annotations.Mapper;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Select;

import java.math.BigDecimal;
import java.util.Collection;
import java.util.Date;
import java.util.List;
import java.util.Map;

/**
 * 分销统计 V2 只读聚合查询层。
 * <p>
 * 通过数据库端聚合与分页替代全表拉取及 N+1 循环查询，不依赖业务写服务。
 * </p>
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Mapper
public interface DistributionStatisticsV2Mapper {

    /**
     * 统计审核通过的分销员数量，传入起止时间时按加入时间过滤。
     *
     * @param status    分销员状态
     * @param startTime 加入时间起始（可选）
     * @param endTime   加入时间结束（可选）
     * @return 分销员数量
     */
    @Select("<script>"
            + "SELECT COUNT(0) FROM li_distribution "
            + "WHERE delete_flag = 0 AND distribution_status = #{status} "
            + "<if test='startTime != null and endTime != null'>AND join_time BETWEEN #{startTime} AND #{endTime}</if>"
            + "</script>")
    Long countDistributors(@Param("status") String status,
                           @Param("startTime") Date startTime,
                           @Param("endTime") Date endTime);

    /**
     * 统计存在上级分销员的下级分销员数量，传入起止时间时按加入时间过滤。
     *
     * @param startTime 加入时间起始（可选）
     * @param endTime   加入时间结束（可选）
     * @return 下级分销员数量
     */
    @Select("<script>"
            + "SELECT COUNT(0) FROM li_distribution "
            + "WHERE delete_flag = 0 AND parent_distribution_id IS NOT NULL "
            + "<if test='startTime != null and endTime != null'>AND join_time BETWEEN #{startTime} AND #{endTime}</if>"
            + "</script>")
    Long countSubDistributors(@Param("startTime") Date startTime,
                              @Param("endTime") Date endTime);

    /**
     * 汇总非退款分销订单的净支出佣金（一级与二级佣金分别扣除售后冲回，下限为 0）。
     *
     * @param refundStatus 退款状态编码
     * @param startTime    创建时间起始（可选）
     * @param endTime      创建时间结束（可选）
     * @return 净佣金总额，单位元
     */
    @Select("<script>"
            + "SELECT COALESCE(SUM("
            + "  GREATEST(COALESCE(rebate, 0) - COALESCE(sell_back_rebate, 0), 0) "
            + "  + GREATEST(COALESCE(invite_commission, 0) - COALESCE(invite_sell_back_rebate, 0), 0)"
            + "), 0) "
            + "FROM li_distribution_order "
            + "WHERE distribution_order_status &lt;&gt; #{refundStatus} "
            + "<if test='startTime != null and endTime != null'>AND create_time BETWEEN #{startTime} AND #{endTime}</if>"
            + "</script>")
    BigDecimal sumNetCommission(@Param("refundStatus") String refundStatus,
                                @Param("startTime") Date startTime,
                                @Param("endTime") Date endTime);

    /**
     * 汇总非退款分销订单的成交销售额与成交客户数。
     *
     * @param refundStatus 退款状态编码
     * @param startTime    创建时间起始（可选）
     * @param endTime      创建时间结束（可选）
     * @return 包含 salesAmount（BigDecimal）与 paidCustomerCount（Long）的聚合结果
     */
    @Select("<script>"
            + "SELECT COALESCE(SUM(COALESCE(oi.flow_price, 0)), 0) AS salesAmount, "
            + "       COUNT(DISTINCT d.member_id) AS paidCustomerCount "
            + "FROM li_distribution_order d "
            + "LEFT JOIN li_order_item oi ON oi.sn = d.order_item_sn "
            + "WHERE d.distribution_order_status &lt;&gt; #{refundStatus} "
            + "<if test='startTime != null and endTime != null'>AND d.create_time BETWEEN #{startTime} AND #{endTime}</if>"
            + "</script>")
    Map<String, Object> selectOrderSalesOverview(@Param("refundStatus") String refundStatus,
                                                 @Param("startTime") Date startTime,
                                                 @Param("endTime") Date endTime);

    /**
     * 统计分享链接访问总人次。
     *
     * @return 访问总人次
     */
    @Select("SELECT COUNT(0) FROM li_distribution_visit_event WHERE delete_flag = 0")
    Long countTotalShareVisits();

    /**
     * 按分销员 ID 集合批量聚合分享次数与分享商品数。
     *
     * @param distributionIds 分销员 ID 集合
     * @param startTime       分享时间起始（可选）
     * @param endTime         分享时间结束（可选）
     * @return 每项包含 distributionId、shareCount、sharedGoodsCount
     */
    @Select("<script>"
            + "SELECT distribution_id AS distributionId, "
            + "       COUNT(0) AS shareCount, "
            + "       COUNT(DISTINCT goods_id) AS sharedGoodsCount "
            + "FROM li_distribution_share_event "
            + "WHERE delete_flag = 0 AND distribution_id IN "
            + "<foreach collection='distributionIds' item='id' open='(' separator=',' close=')'>#{id}</foreach> "
            + "<if test='startTime != null and endTime != null'>AND share_time BETWEEN #{startTime} AND #{endTime}</if> "
            + "GROUP BY distribution_id"
            + "</script>")
    List<Map<String, Object>> aggregateShareByDistributions(@Param("distributionIds") Collection<String> distributionIds,
                                                            @Param("startTime") Date startTime,
                                                            @Param("endTime") Date endTime);

    /**
     * 按分销员 ID 集合批量聚合分享引流访客数与浏览量。
     *
     * @param distributionIds 分销员 ID 集合
     * @param startTime       访问时间起始（可选）
     * @param endTime         访问时间结束（可选）
     * @return 每项包含 distributionId、shareVisitorCount、shareVisitCount
     */
    @Select("<script>"
            + "SELECT distribution_id AS distributionId, "
            + "       COUNT(DISTINCT COALESCE(visitor_id, member_id, id)) AS shareVisitorCount, "
            + "       COUNT(0) AS shareVisitCount "
            + "FROM li_distribution_visit_event "
            + "WHERE delete_flag = 0 AND distribution_id IN "
            + "<foreach collection='distributionIds' item='id' open='(' separator=',' close=')'>#{id}</foreach> "
            + "<if test='startTime != null and endTime != null'>AND visit_time BETWEEN #{startTime} AND #{endTime}</if> "
            + "GROUP BY distribution_id"
            + "</script>")
    List<Map<String, Object>> aggregateVisitByDistributions(@Param("distributionIds") Collection<String> distributionIds,
                                                            @Param("startTime") Date startTime,
                                                            @Param("endTime") Date endTime);

    /**
     * 数据库端按商品聚合分享事件并分页返回商品基础统计。
     *
     * @param page      分页对象
     * @param goodsId   商品 ID（可选）
     * @param startTime 分享时间起始（可选）
     * @param endTime   分享时间结束（可选）
     * @return 商品统计分页结果
     */
    @Select("<script>"
            + "SELECT se.goods_id AS goodsId, "
            + "       MAX(g.goods_name) AS goodsName, "
            + "       COUNT(0) AS shareCount, "
            + "       COUNT(DISTINCT se.distribution_id) AS shareDistributorCount "
            + "FROM li_distribution_share_event se "
            + "LEFT JOIN li_goods g ON g.id = se.goods_id "
            + "WHERE se.delete_flag = 0 AND se.goods_id IS NOT NULL "
            + "<if test='goodsId != null and goodsId != \"\"'>AND se.goods_id = #{goodsId}</if> "
            + "<if test='startTime != null and endTime != null'>AND se.share_time BETWEEN #{startTime} AND #{endTime}</if> "
            + "GROUP BY se.goods_id "
            + "ORDER BY shareCount DESC"
            + "</script>")
    IPage<DistributionGoodsDataVO> selectGoodsSharePage(IPage<DistributionGoodsDataVO> page,
                                                        @Param("goodsId") String goodsId,
                                                        @Param("startTime") Date startTime,
                                                        @Param("endTime") Date endTime);

    /**
     * 按商品 ID 集合批量聚合访问人数。
     *
     * @param goodsIds  商品 ID 集合
     * @param startTime 访问时间起始（可选）
     * @param endTime   访问时间结束（可选）
     * @return 每项包含 goodsId、visitVisitorCount
     */
    @Select("<script>"
            + "SELECT goods_id AS goodsId, "
            + "       COUNT(DISTINCT COALESCE(visitor_id, member_id, id)) AS visitVisitorCount "
            + "FROM li_distribution_visit_event "
            + "WHERE delete_flag = 0 AND goods_id IN "
            + "<foreach collection='goodsIds' item='id' open='(' separator=',' close=')'>#{id}</foreach> "
            + "<if test='startTime != null and endTime != null'>AND visit_time BETWEEN #{startTime} AND #{endTime}</if> "
            + "GROUP BY goods_id"
            + "</script>")
    List<Map<String, Object>> aggregateVisitByGoodsIds(@Param("goodsIds") Collection<String> goodsIds,
                                                       @Param("startTime") Date startTime,
                                                       @Param("endTime") Date endTime);

    /**
     * 按商品 ID 集合批量聚合分销订单的成交金额、净支出佣金、成交客户数及商品名称兜底。
     *
     * @param goodsIds     商品 ID 集合
     * @param refundStatus 退款状态编码
     * @param startTime    订单创建时间起始（可选）
     * @param endTime      订单创建时间结束（可选）
     * @return 每项包含 goodsId、goodsName、dealAmount、commissionAmount、paidBuyerCount
     */
    @Select("<script>"
            + "SELECT d.goods_id AS goodsId, "
            + "       MAX(d.goods_name) AS goodsName, "
            + "       COALESCE(SUM(COALESCE(oi.flow_price, 0)), 0) AS dealAmount, "
            + "       COALESCE(SUM("
            + "         GREATEST(COALESCE(d.rebate, 0) - COALESCE(d.sell_back_rebate, 0), 0) "
            + "         + GREATEST(COALESCE(d.invite_commission, 0) - COALESCE(d.invite_sell_back_rebate, 0), 0)"
            + "       ), 0) AS commissionAmount, "
            + "       COUNT(DISTINCT d.member_id) AS paidBuyerCount "
            + "FROM li_distribution_order d "
            + "LEFT JOIN li_order_item oi ON oi.sn = d.order_item_sn "
            + "WHERE d.distribution_order_status &lt;&gt; #{refundStatus} AND d.goods_id IN "
            + "<foreach collection='goodsIds' item='id' open='(' separator=',' close=')'>#{id}</foreach> "
            + "<if test='startTime != null and endTime != null'>AND d.create_time BETWEEN #{startTime} AND #{endTime}</if> "
            + "GROUP BY d.goods_id"
            + "</script>")
    List<Map<String, Object>> aggregateOrderMetricsByGoodsIds(@Param("goodsIds") Collection<String> goodsIds,
                                                              @Param("refundStatus") String refundStatus,
                                                              @Param("startTime") Date startTime,
                                                              @Param("endTime") Date endTime);
}
