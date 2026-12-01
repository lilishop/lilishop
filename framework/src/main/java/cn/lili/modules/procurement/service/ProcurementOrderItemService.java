package cn.lili.modules.procurement.service;

import cn.lili.modules.procurement.entity.dos.ProcurementOrderItem;

import java.util.List;

/**
 * 采购单明细业务接口
 * 定义采购明细批量保存、查询与更新能力
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
public interface ProcurementOrderItemService {

    /**
     * 批量保存采购单明细
     *
     * @param orderId 采购单ID
     * @param items   采购明细列表
     * @return 是否保存成功
     */
    boolean saveItems(String orderId, List<ProcurementOrderItem> items);

    /**
     * 按采购单 ID 查询明细列表
     *
     * @param orderId 采购单ID
     * @return 采购单明细列表
     */
    List<ProcurementOrderItem> listByOrderId(String orderId);

    /**
     * 按商品名称模糊查询关联的采购单 ID 列表（去重）
     *
     * @param goodsName 商品名称关键词
     * @return 采购单 ID 列表
     */
    List<String> listOrderIdsByGoodsName(String goodsName);

    /**
     * 按主键更新采购单明细
     *
     * @param item 采购单明细
     * @return 是否更新成功
     */
    boolean updateById(ProcurementOrderItem item);
}
