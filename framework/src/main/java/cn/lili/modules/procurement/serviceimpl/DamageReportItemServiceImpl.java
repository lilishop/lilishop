package cn.lili.modules.procurement.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.procurement.entity.dos.DamageReportItem;
import cn.lili.modules.procurement.mapper.DamageReportItemMapper;
import cn.lili.modules.procurement.service.DamageReportItemService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 报损单明细业务实现
 * 提供按报损单ID查询明细及批量保存
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
@Service
@RequiredArgsConstructor
public class DamageReportItemServiceImpl implements DamageReportItemService {

    /** 报损单明细数据访问层 */
    private final DamageReportItemMapper damageReportItemMapper;
    /** 商品 SKU 服务 */
    private final GoodsSkuService goodsSkuService;

    @Override
    public List<DamageReportItem> listByReportId(String reportId) {
        LambdaQueryWrapper<DamageReportItem> wrapper = Wrappers.lambdaQuery();
        wrapper.eq(DamageReportItem::getReportId, reportId);
        List<DamageReportItem> items = damageReportItemMapper.selectList(wrapper);
        items.forEach(this::fillGoodsNameIfMissing);
        return items;
    }

    @Override
    public void saveBatch(List<DamageReportItem> items) {
        if (items == null || items.isEmpty()) {
            return;
        }
        damageReportItemMapper.insert(items);
    }

    /**
     * 明细缺少商品名称时从商品 SKU 缓存回填
     *
     * @param item 报损单明细
     */
    private void fillGoodsNameIfMissing(DamageReportItem item) {
        if (CharSequenceUtil.isNotEmpty(item.getGoodsName()) || CharSequenceUtil.isEmpty(item.getSkuId())) {
            return;
        }
        GoodsSku sku = goodsSkuService.getGoodsSkuByIdFromCache(item.getSkuId());
        if (sku != null) {
            item.setGoodsName(sku.getGoodsName());
        }
    }
}
