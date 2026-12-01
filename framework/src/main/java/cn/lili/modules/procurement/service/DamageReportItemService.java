package cn.lili.modules.procurement.service;

import cn.lili.modules.procurement.entity.dos.DamageReportItem;

import java.util.List;

/**
 * 报损单明细业务接口
 * 提供按报损单ID查询明细及批量保存
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
public interface DamageReportItemService {

    /**
     * 按报损单ID查询明细列表
     *
     * @param reportId 报损单ID
     * @return 报损明细列表
     */
    List<DamageReportItem> listByReportId(String reportId);

    /**
     * 批量保存报损单明细
     *
     * @param items 报损明细列表
     */
    void saveBatch(List<DamageReportItem> items);
}
