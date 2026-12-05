package cn.lili.modules.search.spi;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import cn.lili.modules.search.entity.dos.GoodsRelatedInfo;
import cn.lili.modules.search.entity.dto.GoodsSearchDTO;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;

import java.util.Collections;
import java.util.List;

/**
 * 商品搜索引擎 SPI 扩展接口。
 * <p>
 * 核心仓默认提供轻量级 MySQL 引擎（{@code engineName = "mysql"}），零额外中间件依赖；
 * 外部模块只需实现本接口并注册为 Spring Bean，同时配置 {@code lili.search.engine=<engineName>}，
 * 即可零入侵接入 Meilisearch、Elasticsearch 或 OpenSearch 等外部检索引擎。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public interface GoodsSearchEngine {

    /**
     * 返回当前搜索引擎唯一名称（不区分大小写，如 {@code mysql}、{@code meilisearch}、{@code elasticsearch}）。
     *
     * @return 搜索引擎名称
     */
    String engineName();

    /**
     * 商品分页检索。
     *
     * @param searchDTO 检索条件
     * @param pageVo    分页与排序参数
     * @return 商品索引分页结果
     */
    Page<GoodsIndex> searchGoodsByPage(GoodsSearchDTO searchDTO, PageVO pageVo);

    /**
     * 获取当前检索条件对应的筛选项聚合（品牌、分类、规格参数）。
     *
     * @param goodsSearch 检索条件
     * @param pageVo      分页参数
     * @return 筛选项聚合结果
     */
    GoodsRelatedInfo getSelector(GoodsSearchDTO goodsSearch, PageVO pageVo);

    /**
     * 根据 SKU ID 列表批量查询商品索引数据。
     *
     * @param skuIds SKU ID 列表
     * @param pageVo 分页参数
     * @return 商品索引列表
     */
    List<GoodsIndex> getGoodsBySkuIds(List<String> skuIds, PageVO pageVo);

    /**
     * 根据 SKU ID 获取单条商品索引数据。
     *
     * @param id SKU ID
     * @return 商品索引
     */
    GoodsIndex getGoodsById(String id);

    /**
     * 增量写入或更新单条商品索引（MySQL 默认引擎直查库表无需维护外部索引，默认空实现）。
     *
     * @param goodsIndex 商品索引文档
     */
    default void indexGoods(GoodsIndex goodsIndex) {
    }

    /**
     * 批量写入或更新商品索引。
     *
     * @param goodsIndices 商品索引列表
     */
    default void indexBatch(List<GoodsIndex> goodsIndices) {
        if (goodsIndices == null) {
            return;
        }
        for (GoodsIndex goodsIndex : goodsIndices) {
            indexGoods(goodsIndex);
        }
    }

    /**
     * 从外部搜索引擎删除单条商品索引。
     *
     * @param skuId SKU ID
     */
    default void deleteGoods(String skuId) {
    }

    /**
     * 批量删除外部搜索引擎中的商品索引。
     *
     * @param skuIds SKU ID 列表
     */
    default void deleteBatch(List<String> skuIds) {
        if (skuIds == null) {
            return;
        }
        for (String skuId : skuIds) {
            deleteGoods(skuId);
        }
    }

    /**
     * 搜索联想词建议（外部搜索引擎可覆写返回前缀/拼音补全结果）。
     *
     * @param keyword 输入关键词
     * @param limit   最大返回条数
     * @return 联想词列表
     */
    default List<String> suggest(String keyword, int limit) {
        return Collections.emptyList();
    }
}
