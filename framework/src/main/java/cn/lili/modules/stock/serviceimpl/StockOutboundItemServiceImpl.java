package cn.lili.modules.stock.serviceimpl;

import cn.lili.modules.stock.entity.dos.StockOutboundItem;
import cn.lili.modules.stock.mapper.StockOutboundItemMapper;
import cn.lili.modules.stock.service.StockOutboundItemService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.Collections;
import java.util.List;

/**
 * 商家出库单明细业务实现类
 *
 * @author Bulbasaur
 * @since 2026-11-12
 */
@Service
@RequiredArgsConstructor
public class StockOutboundItemServiceImpl implements StockOutboundItemService {

    /** 商家出库单明细数据访问 */
    private final StockOutboundItemMapper stockOutboundItemMapper;

    @Override
    public List<StockOutboundItem> listByOutboundId(String outboundId) {
        if (outboundId == null || outboundId.isBlank()) {
            return Collections.emptyList();
        }
        return stockOutboundItemMapper.selectList(new LambdaQueryWrapper<StockOutboundItem>()
                .eq(StockOutboundItem::getOutboundId, outboundId)
                .orderByAsc(StockOutboundItem::getId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean deleteByOutboundId(String outboundId) {
        if (outboundId == null || outboundId.isBlank()) {
            return false;
        }
        return stockOutboundItemMapper.delete(new LambdaQueryWrapper<StockOutboundItem>()
                .eq(StockOutboundItem::getOutboundId, outboundId)) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveBatch(List<StockOutboundItem> items) {
        if (items == null || items.isEmpty()) {
            return false;
        }
        stockOutboundItemMapper.insert(items);
        return true;
    }
}
