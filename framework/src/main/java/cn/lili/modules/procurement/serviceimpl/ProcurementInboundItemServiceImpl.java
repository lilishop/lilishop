package cn.lili.modules.procurement.serviceimpl;

import cn.lili.modules.procurement.entity.dos.ProcurementInboundItem;
import cn.lili.modules.procurement.mapper.ProcurementInboundItemMapper;
import cn.lili.modules.procurement.service.ProcurementInboundItemService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 采购入库明细业务实现
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
@Service
@RequiredArgsConstructor
public class ProcurementInboundItemServiceImpl implements ProcurementInboundItemService {

    /** 采购入库明细数据访问层 */
    private final ProcurementInboundItemMapper procurementInboundItemMapper;

    @Override
    public List<ProcurementInboundItem> listByInboundId(String inboundId) {
        return procurementInboundItemMapper.selectList(Wrappers.<ProcurementInboundItem>lambdaQuery()
                .eq(ProcurementInboundItem::getInboundId, inboundId));
    }

    @Override
    public void saveBatch(List<ProcurementInboundItem> items) {
        if (items == null || items.isEmpty()) {
            return;
        }
        procurementInboundItemMapper.insert(items);
    }
}
