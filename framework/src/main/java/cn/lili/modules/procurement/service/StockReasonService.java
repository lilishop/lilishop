package cn.lili.modules.procurement.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.procurement.entity.dos.StockReason;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;

/**
 * 出入库原因业务接口
 * 定义分页查询及基础维护能力
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
public interface StockReasonService {

    /**
     * 分页查询出入库原因
     *
     * @param reason   原因关键词
     * @param category 类别
     * @param page     分页参数
     * @return 出入库原因分页数据
     */
    IPage<StockReason> page(String reason, String category, Page<StockReason> page);

    /**
     * 分页查询出入库原因。
     *
     * @param reason   原因关键词
     * @param category 类别
     * @param pageVO   分页参数
     * @return 出入库原因分页数据
     */
    IPage<StockReason> page(String reason, String category, PageVO pageVO);

    /**
     * 新增出入库原因
     *
     * @param stockReason 出入库原因
     * @return 是否保存成功
     */
    boolean save(StockReason stockReason);

    /**
     * 按主键更新出入库原因
     *
     * @param stockReason 出入库原因
     * @return 是否更新成功
     */
    boolean updateById(StockReason stockReason);

    /**
     * 按主键删除出入库原因
     *
     * @param id 出入库原因ID
     * @return 是否删除成功
     */
    boolean removeById(String id);
}
