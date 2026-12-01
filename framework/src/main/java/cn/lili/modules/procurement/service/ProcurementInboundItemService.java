package cn.lili.modules.procurement.service;

import cn.lili.modules.procurement.entity.dos.ProcurementInboundItem;

import java.util.List;

/**
 * 采购入库明细业务接口
 * 定义入库明细的基础操作能力
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
public interface ProcurementInboundItemService {

    /**
     * 按采购入库单 ID 查询入库明细列表
     *
     * @param inboundId 采购入库单ID
     * @return 入库明细列表
     */
    List<ProcurementInboundItem> listByInboundId(String inboundId);

    /**
     * 批量保存采购入库明细
     *
     * @param items 入库明细列表
     */
    void saveBatch(List<ProcurementInboundItem> items);
}
