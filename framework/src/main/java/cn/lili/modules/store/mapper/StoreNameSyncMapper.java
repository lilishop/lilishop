package cn.lili.modules.store.mapper;

import org.apache.ibatis.annotations.Mapper;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Update;

import java.util.List;

/**
 * 店铺名称冗余字段同步数据访问层。
 * <p>
 * 仅允许按固定白名单表同步 {@code store_name}，避免事件监听器反向耦合数十个业务服务，
 * 也不必为同步店铺名在各业务接口上暴露通用 {@code update(Wrapper)} 方法。
 * </p>
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Mapper
public interface StoreNameSyncMapper {

    /**
     * 允许同步店铺名称的固定表白名单（覆盖原 StoreChangeEvent 全部 20 张冗余表）。
     */
    List<String> SYNC_TABLES = List.of(
            "li_member_coupon",
            "li_coupon_activity",
            "li_kanjia_activity_goods",
            "li_points_goods",
            "li_promotion_goods",
            "li_seckill",
            "li_coupon",
            "li_full_discount",
            "li_pintuan",
            "li_seckill_apply",
            "li_receipt",
            "li_order",
            "li_store_flow",
            "li_after_sale",
            "li_order_complaint",
            "li_store_message",
            "li_member_evaluation",
            "li_bill",
            "li_distribution_order",
            "li_distribution_goods"
    );

    /**
     * 校验表名位于白名单后执行单表店铺名称同步。
     *
     * @param tableName 白名单表名
     * @param storeId   店铺 ID
     * @param storeName 新店铺名称
     * @return 受影响行数
     */
    default int updateStoreNameSafely(String tableName, String storeId, String storeName) {
        if (tableName == null || !SYNC_TABLES.contains(tableName)) {
            throw new IllegalArgumentException("非法店铺名称同步表: " + tableName);
        }
        return updateStoreNameByTable(tableName, storeId, storeName);
    }

    /**
     * 按白名单表名批量更新指定店铺的冗余店铺名称。
     *
     * @param tableName 白名单表名（仅允许经 {@link #updateStoreNameSafely} 校验后传入）
     * @param storeId   店铺 ID
     * @param storeName 新店铺名称
     * @return 受影响行数
     */
    @Update("UPDATE ${tableName} SET store_name = #{storeName} WHERE store_id = #{storeId}")
    int updateStoreNameByTable(@Param("tableName") String tableName,
                               @Param("storeId") String storeId,
                               @Param("storeName") String storeName);
}
