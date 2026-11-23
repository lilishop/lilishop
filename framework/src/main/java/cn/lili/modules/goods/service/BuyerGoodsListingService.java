package cn.lili.modules.goods.service;

import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsSearchParams;
import cn.lili.modules.goods.mapper.GoodsMapper;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.goods.support.GoodsStockVisibilitySupport;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import java.util.List;

/**
 * 买家基础商品列表查询，复用现有参数构造和分页方式，独立应用前台展示规则以免影响后台盘点与补货。
 * @author Bulbasaur
 * @since 2026-11-23
 */
@Service
@RequiredArgsConstructor
public class BuyerGoodsListingService {
    private final GoodsMapper goodsMapper;
    private final GoodsSkuMapper skuMapper;
    private final GoodsStockVisibilitySupport stockVisibility;

    /**
     * 查询前台SPU分页，库存条件在数据库计数与分页之前应用。
     * @param params 既有商品筛选和分页参数
     * @return 商品分页
     */
    public IPage<Goods> goodsPage(GoodsSearchParams params) {
        var query = params.<Goods>queryWrapper();
        stockVisibility.applyGoods(query);
        return goodsMapper.selectPage(PageUtil.initPage(params), query);
    }

    /**
     * 查询前台基础SKU列表，展示开关由服务端读取，客户端不能覆盖。
     * @param params 既有商品筛选参数
     * @return 过滤后的SKU列表
     */
    public List<GoodsSku> skuList(GoodsSearchParams params) {
        var query = params.<GoodsSku>queryWrapper();
        stockVisibility.applySku(query, "");
        return skuMapper.selectList(query);
    }
}
