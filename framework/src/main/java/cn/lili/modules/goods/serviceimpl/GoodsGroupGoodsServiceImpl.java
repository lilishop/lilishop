/**
 * 作者：mike
 * 日期：2026-03-30
 */
package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.GoodsGroupGoods;
import cn.lili.modules.goods.mapper.GoodsGroupGoodsMapper;
import cn.lili.modules.goods.service.GoodsGroupGoodsService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 商品分组-商品关联业务服务实现类。
 * <p>
 * 提供对分组与商品关联关系的批量更新能力。
 * </p>
 *
 * @author mike
 * @date 2026-03-30
 */
@Service
@RequiredArgsConstructor
public class GoodsGroupGoodsServiceImpl implements GoodsGroupGoodsService {

    /** 商品分组关联数据访问 */
    private final GoodsGroupGoodsMapper goodsGroupGoodsMapper;

    @Override
    public long countByGroupId(String groupId) {
        return goodsGroupGoodsMapper.selectCount(Wrappers.<GoodsGroupGoods>lambdaQuery()
                .eq(GoodsGroupGoods::getGroupId, groupId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateGroupGoods(String groupId, List<String> goodsIds) {
        if (goodsIds == null || goodsIds.isEmpty()) {
            return true;
        }

        List<String> cleanGoodsIds = goodsIds.stream()
                .filter(i -> i != null && !i.trim().isEmpty())
                .map(String::trim)
                .distinct()
                .toList();
        if (cleanGoodsIds.isEmpty()) {
            return true;
        }

        // 批量设置分组：仅重置本次选中商品的分组，不影响其他商品
        goodsGroupGoodsMapper.delete(Wrappers.<GoodsGroupGoods>lambdaQuery()
                .in(GoodsGroupGoods::getGoodsId, cleanGoodsIds));

        for (String goodsId : cleanGoodsIds) {
            GoodsGroupGoods rel = new GoodsGroupGoods();
            rel.setGroupId(groupId);
            rel.setGoodsId(goodsId);
            goodsGroupGoodsMapper.insert(rel);
        }
        return true;
    }

}
