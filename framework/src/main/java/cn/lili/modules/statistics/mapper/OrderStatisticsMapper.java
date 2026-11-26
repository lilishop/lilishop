package cn.lili.modules.statistics.mapper;

import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.vo.OrderSimpleVO;
import cn.lili.modules.statistics.entity.vo.GoodsRankVO;
import cn.lili.modules.statistics.entity.vo.OrderStatisticsDataVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Constants;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Select;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;

/**
 * 订单销售统计数据处理层，排除零现金抽奖奖品，避免奖品履约计入销售订单数或销售量。
 *
 * @author Bulbasaur
 * @since 2020/11/17 7:34 下午
 */
public interface OrderStatisticsMapper extends BaseMapper<Order> {

    /**
     * 获取订单统计数据
     *
     * @param queryWrapper 查询条件
     * @return 订单统计列表
     */
    @Select("SELECT DATE_FORMAT(create_time,'%Y-%m-%d') AS create_time,sum(flow_price) AS price FROM (SELECT * FROM li_order WHERE COALESCE(order_promotion_type,'') <> 'LOTTERY') stats_orders " +
            " ${ew.customSqlSegment}")
    List<OrderStatisticsDataVO> getOrderStatisticsData(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    /**
     * 订单数量
     *
     * @param queryWrapper 查询条件
     * @return 订单数量
     */
    @Select("SELECT count(0) FROM (SELECT * FROM li_order WHERE COALESCE(order_promotion_type,'') <> 'LOTTERY') stats_orders ${ew.customSqlSegment}")
    Integer count(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    /**
     * 查询订单简短信息分页
     *
     * @param page         分页
     * @param queryWrapper 查询条件
     * @return 简短订单分页
     */
    @Select("select o.sn,o.flow_price,o.create_time,o.order_status,o.pay_status,o.payment_method,o.payment_time,o.member_name,o.store_name as store_name,o.store_id as store_id,o.client_type,o.order_type,o.deliver_status " +
            ",GROUP_CONCAT(oi.goods_id) as group_goods_id," +
            " GROUP_CONCAT(oi.sku_id) as group_sku_id," +
            " GROUP_CONCAT(oi.num) as group_num" +
            ",GROUP_CONCAT(oi.image) as group_images" +
            ",GROUP_CONCAT(oi.goods_name) as group_name " +
            ",GROUP_CONCAT(oi.after_sale_status) as group_after_sale_status" +
            ",GROUP_CONCAT(oi.complain_status) as group_complain_status" +
            ",GROUP_CONCAT(oi.comment_status) as group_comment_status" +
            ",GROUP_CONCAT(oi.sn) as group_order_items_sn " +
            ",GROUP_CONCAT(oi.goods_price) as group_goods_price " +
            " FROM (SELECT * FROM li_order WHERE COALESCE(order_promotion_type,'') <> 'LOTTERY') o INNER JOIN li_order_item AS oi on o.sn = oi.order_sn ${ew.customSqlSegment} ")
    IPage<OrderSimpleVO> queryByParams(IPage<OrderSimpleVO> page, @Param(Constants.WRAPPER) Wrapper<OrderSimpleVO> queryWrapper);


    /**
     * 查询已付款未全部退款的订单数量
     */
    @Select("SELECT COALESCE(COUNT(DISTINCT order_sn), 0)  FROM (SELECT * FROM li_order_item WHERE COALESCE(promotion_type,'') <> 'LOTTERY') stats_items ${ew.customSqlSegment} ")
    Long getPayOrderNum(@Param(Constants.WRAPPER) Wrapper<OrderItem> queryWrapper);
    /**
     * 查询已付款未全部退款的订单金额
     */
    @Select("SELECT COALESCE(SUM( oi.flow_price )- SUM( oi.refund_price ), 0) FROM li_order_item oi INNER JOIN li_order o ON o.sn=oi.order_sn ${ew.customSqlSegment} ")
    BigDecimal getPayOrderPrice(@Param(Constants.WRAPPER) Wrapper<OrderItem> queryWrapper);
    
    /**
     * 查询商品价格
     */
    @Select("SELECT COALESCE(SUM(goods_price), 0) FROM (SELECT * FROM li_order_item WHERE COALESCE(promotion_type,'') <> 'LOTTERY') stats_items ${ew.customSqlSegment} ")
    BigDecimal getGoodsPrice(@Param(Constants.WRAPPER) Wrapper<OrderItem> queryWrapper);
    
    @Select("SELECT COALESCE(SUM( oi.refund_price ), 0) FROM li_order_item oi INNER JOIN li_order o ON o.sn=oi.order_sn ${ew.customSqlSegment} ")
    BigDecimal getRefundPrice(@Param(Constants.WRAPPER) Wrapper<OrderItem> queryWrapper);

    @Select("SELECT DATE_FORMAT(create_time,'%Y-%m-%d') AS create_time, COUNT(0) AS order_num, COALESCE(SUM(flow_price),0) AS price " +
            "FROM (SELECT * FROM li_order WHERE COALESCE(order_promotion_type,'') <> 'LOTTERY') stats_orders ${ew.customSqlSegment}")
    List<Map<String, Object>> groupOrderByDay(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    @Select("SELECT DATE_FORMAT(payment_time,'%Y-%m-%d') AS create_time, COUNT(0) AS order_num, COALESCE(SUM(flow_price),0) AS price " +
            "FROM (SELECT * FROM li_order WHERE COALESCE(order_promotion_type,'') <> 'LOTTERY') stats_orders ${ew.customSqlSegment}")
    List<Map<String, Object>> groupPaymentByDay(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    @Select("SELECT DATE_FORMAT(IFNULL(refund_time, update_time),'%Y-%m-%d') AS create_time, COUNT(0) AS order_num, COALESCE(SUM(actual_refund_price),0) AS price " +
            "FROM li_after_sale ${ew.customSqlSegment}")
    List<Map<String, Object>> groupRefundByDay(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    @Select("SELECT COALESCE(SUM(oi.flow_price),0) FROM li_order_item oi INNER JOIN li_order o ON o.sn=oi.order_sn ${ew.customSqlSegment}")
    BigDecimal sumGoodsSalesAmount(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    @Select("SELECT COALESCE(SUM(oi.num),0) FROM li_order_item oi INNER JOIN li_order o ON o.sn=oi.order_sn ${ew.customSqlSegment}")
    Long sumGoodsSalesNum(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    @Select("SELECT COALESCE(SUM(actual_refund_price),0) FROM li_after_sale ${ew.customSqlSegment}")
    BigDecimal sumGoodsRefundAmount(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    @Select("SELECT COALESCE(SUM(num),0) FROM li_after_sale ${ew.customSqlSegment}")
    Long sumGoodsRefundNum(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    @Select("SELECT oi.sku_id AS skuId, MAX(oi.goods_name) AS skuName, COALESCE(SUM(oi.flow_price),0) AS amount " +
            "FROM li_order_item oi INNER JOIN li_order o ON o.sn=oi.order_sn ${ew.customSqlSegment}")
    List<GoodsRankVO> rankSalesBySku(@Param(Constants.WRAPPER) Wrapper queryWrapper);

    @Select("SELECT sku_id AS skuId, MAX(goods_name) AS skuName, COALESCE(SUM(actual_refund_price),0) AS amount " +
            "FROM li_after_sale ${ew.customSqlSegment}")
    List<GoodsRankVO> rankRefundBySku(@Param(Constants.WRAPPER) Wrapper queryWrapper);
}
