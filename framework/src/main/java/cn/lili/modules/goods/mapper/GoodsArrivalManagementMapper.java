package cn.lili.modules.goods.mapper;

import cn.lili.modules.goods.entity.dto.GoodsArrivalSearchParams;
import cn.lili.modules.goods.entity.vos.GoodsArrivalSummaryVO;
import cn.lili.modules.goods.entity.vos.GoodsArrivalRecordVO;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Select;

/**
 * 缺货登记后台分页查询，SQL始终参数化，店铺边界与查询一起执行，避免分页后过滤导致越权及数量泄露。
 * @author Bulbasaur
 * @since 2026-11-23
 */
public interface GoodsArrivalManagementMapper {
    /**
     * 按SKU聚合全部登记，商家只展示仍有有效待提醒登记的SKU；筛选在聚合后、分页前执行。
     * 历史登记参与累计统计但不删除，状态筛选不改变有效待提醒人数口径。
     * @param page 固定排序分页，服务端限制每页最多100条
     * @param query 搜索条件
     * @param storeScope 已由服务端确定的店铺范围，平台未选择店铺时为空
     * @param pendingOnly 仅商家端由服务端固定为true，平台为false，与店铺筛选相互独立
     * @return SKU汇总分页
     */
    @Select("""
      <script>
      SELECT r.sku_id, MAX(r.goods_id) goods_id,
        COALESCE(MAX(s.goods_name),'商品已移除') goods_name, MAX(s.simple_specs) specs,
        MAX(s.thumbnail) thumbnail, MAX(s.store_id) store_id, MAX(s.store_name) store_name,
        MAX(s.quantity) quantity, COUNT(*) registration_count,
        COUNT(DISTINCT CASE WHEN r.active_slot=1 AND r.status IN ('WAITING','PROCESSING') THEN r.member_id END) pending_count,
        SUM(CASE WHEN r.notice_status='SUCCESS' THEN 1 ELSE 0 END) notice_success_count,
        SUM(CASE WHEN r.notice_status='FAILED' THEN 1 ELSE 0 END) abnormal_count,
        MAX(r.create_time) last_registration_time,
        MAX(CASE WHEN s.id IS NOT NULL AND s.delete_flag=b'0' AND s.goods_type IN ('PHYSICAL_GOODS','VIRTUAL_GOODS') THEN 1 ELSE 0 END) restock_allowed
      FROM li_goods_arrival_registration r LEFT JOIN li_goods_sku s ON s.id=r.sku_id
      WHERE r.delete_flag=b'0'
      <if test="storeScope != null">AND s.store_id=#{storeScope}</if>
      <if test="query.goodsName != null and query.goodsName != ''">AND s.goods_name LIKE CONCAT('%',#{query.goodsName},'%')</if>
      <if test="query.skuId != null and query.skuId != ''">AND r.sku_id=#{query.skuId}</if>
      GROUP BY r.sku_id
      <trim prefix="HAVING" prefixOverrides="AND">
        <if test="pendingOnly">AND pending_count&gt;0</if>
        <if test="query.status != null and query.status != ''">AND SUM(CASE WHEN r.status=#{query.status} THEN 1 ELSE 0 END)&gt;0</if>
      </trim>
      ORDER BY pending_count DESC, last_registration_time DESC, r.sku_id
      </script>
      """)
    IPage<GoodsArrivalSummaryVO> summary(Page<GoodsArrivalSummaryVO> page, @Param("query") GoodsArrivalSearchParams query,
                                       @Param("storeScope") String storeScope, @Param("pendingOnly") boolean pendingOnly);

    /**
     * 查看SKU各轮通知结果，仅投影不含用户身份的列，店铺范围在SQL中限定。
     * @param page 固定排序分页
     * @param query SKU与登记状态
     * @param storeScope 服务端确定的店铺范围
     * @return 脱敏通知记录分页
     */
    @Select("""
      <script>
      SELECT r.id,r.status,r.create_time,r.expires_at,r.notice_status,r.notice_attempts,r.notice_next_at
      FROM li_goods_arrival_registration r LEFT JOIN li_goods_sku s ON s.id=r.sku_id
      WHERE r.delete_flag=b'0' AND r.sku_id=#{query.skuId}
      <if test="storeScope != null">AND s.store_id=#{storeScope}</if>
      <if test="query.status != null and query.status != ''">AND r.status=#{query.status}</if>
      ORDER BY r.create_time DESC,r.id DESC
      </script>
      """)
    IPage<GoodsArrivalRecordVO> records(Page<GoodsArrivalRecordVO> page, @Param("query") GoodsArrivalSearchParams query,
                                      @Param("storeScope") String storeScope);
}
