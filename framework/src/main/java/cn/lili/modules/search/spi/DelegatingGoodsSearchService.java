package cn.lili.modules.search.spi;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import cn.lili.modules.search.entity.dos.GoodsRelatedInfo;
import cn.lili.modules.search.entity.dto.GoodsSearchDTO;
import cn.lili.modules.search.service.GoodsSearchService;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.springframework.context.annotation.Primary;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 基于 SPI 注册中心的商品搜索主入口（{@code @Primary}）。
 * <p>
 * 保持原有 {@link GoodsSearchService} 业务接口不变，将所有检索请求透明路由至 {@link GoodsSearchEngineRegistry#activeEngine()}；
 * 默认走内置 MySQL 引擎，配置外部搜索引擎（如 Meilisearch / Elasticsearch）后零改动切换全站搜索流量。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Primary
@Service
public class DelegatingGoodsSearchService implements GoodsSearchService {

    /** 商品搜索引擎 SPI 注册中心 */
    private final GoodsSearchEngineRegistry engineRegistry;

    /**
     * 构造基于 SPI 的商品搜索委派服务。
     *
     * @param engineRegistry 商品搜索引擎 SPI 注册中心
     */
    public DelegatingGoodsSearchService(GoodsSearchEngineRegistry engineRegistry) {
        this.engineRegistry = engineRegistry;
    }

    @Override
    public Page<GoodsIndex> searchGoodsByPage(GoodsSearchDTO searchDTO, PageVO pageVo) {
        return engineRegistry.activeEngine().searchGoodsByPage(searchDTO, pageVo);
    }

    @Override
    public GoodsRelatedInfo getSelector(GoodsSearchDTO goodsSearch, PageVO pageVo) {
        return engineRegistry.activeEngine().getSelector(goodsSearch, pageVo);
    }

    @Override
    public List<GoodsIndex> getGoodsBySkuIds(List<String> skuIds, PageVO pageVo) {
        return engineRegistry.activeEngine().getGoodsBySkuIds(skuIds, pageVo);
    }

    @Override
    public GoodsIndex getGoodsById(String id) {
        return engineRegistry.activeEngine().getGoodsById(id);
    }
}
