package cn.lili.modules.procurement.serviceimpl;

import cn.lili.modules.procurement.entity.dos.ProcurementOrderItem;
import cn.lili.modules.procurement.mapper.ProcurementOrderItemMapper;
import cn.lili.modules.procurement.service.ProcurementOrderItemService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;
import java.util.stream.Collectors;

/**
 * 采购单明细业务实现
 * 提供采购明细的批量保存、查询与更新
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
@Service
@RequiredArgsConstructor
public class ProcurementOrderItemServiceImpl implements ProcurementOrderItemService {

    /** 采购单明细数据访问层 */
    private final ProcurementOrderItemMapper procurementOrderItemMapper;

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveItems(String orderId, List<ProcurementOrderItem> items) {
        if (items == null || items.isEmpty()) {
            return true;
        }
        for (ProcurementOrderItem item : items) {
            item.setProcurementOrderId(orderId);
            if (item.getReceivedQuantity() == null) {
                item.setReceivedQuantity(0);
            }
        }
        procurementOrderItemMapper.insert(items);
        return true;
    }

    @Override
    public List<ProcurementOrderItem> listByOrderId(String orderId) {
        return procurementOrderItemMapper.selectList(Wrappers.<ProcurementOrderItem>lambdaQuery()
                .eq(ProcurementOrderItem::getProcurementOrderId, orderId));
    }

    @Override
    public List<String> listOrderIdsByGoodsName(String goodsName) {
        return procurementOrderItemMapper.selectList(Wrappers.<ProcurementOrderItem>lambdaQuery()
                        .like(ProcurementOrderItem::getGoodsName, goodsName))
                .stream()
                .map(ProcurementOrderItem::getProcurementOrderId)
                .distinct()
                .collect(Collectors.toList());
    }

    @Override
    public boolean updateById(ProcurementOrderItem item) {
        return procurementOrderItemMapper.updateById(item) > 0;
    }
}
