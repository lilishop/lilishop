package cn.lili.modules.procurement.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.procurement.entity.dos.StockReason;
import cn.lili.modules.procurement.mapper.StockReasonMapper;
import cn.lili.modules.procurement.service.StockReasonService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 出入库原因业务实现
 * 提供出入库原因的分页查询、增删改能力
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
@Service
@RequiredArgsConstructor
public class StockReasonServiceImpl implements StockReasonService {

    /** 出入库原因数据访问层 */
    private final StockReasonMapper stockReasonMapper;

    @Override
    public IPage<StockReason> page(String reason, String category, Page<StockReason> page) {
        LambdaQueryWrapper<StockReason> wrapper = new LambdaQueryWrapper<>();
        if (CharSequenceUtil.isNotEmpty(reason)) {
            wrapper.like(StockReason::getReason, reason);
        }
        if (CharSequenceUtil.isNotEmpty(category)) {
            wrapper.eq(StockReason::getCategory, category);
        }
        wrapper.orderByDesc(StockReason::getCreateTime);
        return stockReasonMapper.selectPage(page, wrapper);
    }

    @Override
    public IPage<StockReason> page(String reason, String category, PageVO pageVO) {
        Page<StockReason> page = new Page<>(pageVO.getPageNumber(), pageVO.getPageSize());
        return this.page(reason, category, page);
    }

    @Override
    public boolean save(StockReason stockReason) {
        return stockReasonMapper.insert(stockReason) > 0;
    }

    @Override
    public boolean updateById(StockReason stockReason) {
        return stockReasonMapper.updateById(stockReason) > 0;
    }

    @Override
    public boolean removeById(String id) {
        return stockReasonMapper.deleteById(id) > 0;
    }
}
