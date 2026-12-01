package cn.lili.modules.procurement.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.SnowFlake;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.procurement.entity.dos.InventoryCount;
import cn.lili.modules.procurement.entity.dos.InventoryCountItem;
import cn.lili.modules.procurement.mapper.InventoryCountItemMapper;
import cn.lili.modules.procurement.mapper.InventoryCountMapper;
import cn.lili.modules.procurement.service.InventoryCountService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Date;
import java.util.List;

/**
 * 盘点单业务实现
 * 生成盘点单并快照SKU库存，提供分页查询
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
@Service
@RequiredArgsConstructor
public class InventoryCountServiceImpl implements InventoryCountService {

    /** 盘点单数据访问层 */
    private final InventoryCountMapper inventoryCountMapper;
    /** 商品 SKU 服务 */
    private final GoodsSkuService goodsSkuService;
    /** 盘点单明细数据访问层 */
    private final InventoryCountItemMapper inventoryCountItemMapper;

    @Override
    public InventoryCount getById(String id) {
        return inventoryCountMapper.selectById(id);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public InventoryCount create() {
        AuthUser user = UserContext.getCurrentUser();
        if (user == null || CharSequenceUtil.isEmpty(user.getStoreId())) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        InventoryCount count = new InventoryCount();
        count.setSn(SnowFlake.createStr("IC"));
        count.setStoreId(user.getStoreId());
        count.setMakerId(user.getClerkId());
        count.setMakerName(user.getUsername());
        count.setCountTime(new Date());
        inventoryCountMapper.insert(count);

        LambdaQueryWrapper<GoodsSku> wrapper = Wrappers.<GoodsSku>lambdaQuery().eq(GoodsSku::getStoreId, user.getStoreId());
        List<GoodsSku> skus = goodsSkuService.list(wrapper);
        List<InventoryCountItem> items = new ArrayList<>();
        for (GoodsSku sku : skus) {
            InventoryCountItem item = new InventoryCountItem();
            item.setCountId(count.getId());
            item.setGoodsId(sku.getGoodsId());
            item.setSkuId(sku.getId());
            item.setGoodsName(sku.getGoodsName());
            item.setSkuName(sku.getSimpleSpecs());
            item.setMarketEnable(sku.getMarketEnable());
            Integer stock = goodsSkuService.getStock(sku.getId());
            item.setQuantity(stock == null ? 0 : stock);
            items.add(item);
        }
        if (!items.isEmpty()) {
            // 使用Mapper批量插入以保持风格与现有实现一致
            for (InventoryCountItem item : items) {
                inventoryCountItemMapper.insert(item);
            }
        }
        count.setItemTotal(items.size());
        inventoryCountMapper.updateById(count);
        return count;
    }

    @Override
    public IPage<InventoryCount> page(PageVO pageVO) {
        AuthUser user = UserContext.getCurrentUser();
        LambdaQueryWrapper<InventoryCount> wrapper = Wrappers.lambdaQuery();
        if (user != null && CharSequenceUtil.isNotEmpty(user.getStoreId())) {
            wrapper.eq(InventoryCount::getStoreId, user.getStoreId());
        }
        wrapper.orderByDesc(InventoryCount::getCreateTime);
        return inventoryCountMapper.selectPage(PageUtil.initPage(pageVO), wrapper);
    }
}
