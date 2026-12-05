package cn.lili.modules.search.spi;

import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import cn.lili.modules.search.entity.dos.GoodsRelatedInfo;
import cn.lili.modules.search.entity.dto.GoodsSearchDTO;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 商品搜索引擎 SPI 注册中心与委派服务单元测试。
 * 验证默认使用 MySQL 引擎、切换外部自定义引擎（如 Meilisearch）零改动生效及非法引擎名拦截。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class GoodsSearchEngineRegistryTest {

    /**
     * 验证默认配置路由至 mysql 引擎，修改配置为 meilisearch 后全量检索与索引同步切换至外部 SPI 引擎。
     */
    @Test
    void delegatingServiceShouldSwitchBetweenMysqlAndCustomSearchEngine() {
        GoodsSearchEngine mysqlEngine = mock(GoodsSearchEngine.class);
        when(mysqlEngine.engineName()).thenReturn("mysql");
        Page<GoodsIndex> mysqlPage = new Page<>(1, 10);
        mysqlPage.setTotal(1);
        when(mysqlEngine.searchGoodsByPage(any(), any())).thenReturn(mysqlPage);

        AtomicReference<GoodsIndex> indexed = new AtomicReference<>();
        AtomicReference<String> deletedId = new AtomicReference<>();
        Page<GoodsIndex> meiliPage = new Page<>(1, 10);
        meiliPage.setTotal(42);
        GoodsRelatedInfo meiliSelector = new GoodsRelatedInfo();
        GoodsIndex meiliDoc = new GoodsIndex();
        meiliDoc.setId("sku-100");

        GoodsSearchEngine meiliEngine = new GoodsSearchEngine() {
            @Override
            public String engineName() {
                return "Meilisearch";
            }

            @Override
            public Page<GoodsIndex> searchGoodsByPage(GoodsSearchDTO searchDTO, PageVO pageVo) {
                return meiliPage;
            }

            @Override
            public GoodsRelatedInfo getSelector(GoodsSearchDTO goodsSearch, PageVO pageVo) {
                return meiliSelector;
            }

            @Override
            public List<GoodsIndex> getGoodsBySkuIds(List<String> skuIds, PageVO pageVo) {
                return List.of(meiliDoc);
            }

            @Override
            public GoodsIndex getGoodsById(String id) {
                return meiliDoc;
            }

            @Override
            public void indexGoods(GoodsIndex goodsIndex) {
                indexed.set(goodsIndex);
            }

            @Override
            public void deleteGoods(String skuId) {
                deletedId.set(skuId);
            }
        };

        GoodsSearchProperties properties = new GoodsSearchProperties();
        GoodsSearchEngineRegistry registry = new GoodsSearchEngineRegistry(properties, List.of(mysqlEngine, meiliEngine));
        DelegatingGoodsSearchService service = new DelegatingGoodsSearchService(registry);

        assertTrue(registry.registeredEngines().containsAll(List.of("mysql", "meilisearch")));

        // 1. 默认路由至 mysql
        Page<GoodsIndex> defaultResult = service.searchGoodsByPage(new GoodsSearchDTO(), new PageVO());
        assertEquals(1L, defaultResult.getTotal());
        verify(mysqlEngine).searchGoodsByPage(any(), any());

        // 2. 切换为 meilisearch（大小写无关）
        properties.setEngine("MEILISEARCH");
        assertEquals(42L, service.searchGoodsByPage(new GoodsSearchDTO(), new PageVO()).getTotal());
        assertSame(meiliSelector, service.getSelector(new GoodsSearchDTO(), new PageVO()));
        assertEquals(1, service.getGoodsBySkuIds(List.of("sku-100"), new PageVO()).size());
        assertSame(meiliDoc, service.getGoodsById("sku-100"));

        registry.syncIndex(meiliDoc);
        registry.syncDelete("sku-100");
        assertSame(meiliDoc, indexed.get());
        assertEquals("sku-100", deletedId.get());
    }

    /**
     * 验证配置未注册的搜索引擎标识时快速抛出 ServiceException。
     */
    @Test
    void registryShouldFailFastWhenConfiguredEngineIsNotRegistered() {
        GoodsSearchProperties properties = new GoodsSearchProperties();
        properties.setEngine("opensearch");
        GoodsSearchEngine mysqlEngine = mock(GoodsSearchEngine.class);
        when(mysqlEngine.engineName()).thenReturn("mysql");

        GoodsSearchEngineRegistry registry = new GoodsSearchEngineRegistry(properties, List.of(mysqlEngine));
        ServiceException ex = assertThrows(ServiceException.class, registry::activeEngine);
        assertTrue(ex.getMsg().contains("opensearch"));
    }
}
