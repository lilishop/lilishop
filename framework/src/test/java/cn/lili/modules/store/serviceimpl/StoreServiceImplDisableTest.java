package cn.lili.modules.store.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.modules.goods.support.GoodsSkuReadSupport;
import cn.lili.modules.goods.support.GoodsStoreMarketSupport;
import cn.lili.modules.member.mapper.FootprintMapper;
import cn.lili.modules.member.service.ClerkService;
import cn.lili.modules.member.support.MemberAccountSupport;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.mapper.StoreMapper;
import cn.lili.modules.store.service.StoreDetailService;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 关店仅下架商品，不软删卡池。
 *
 * @author Mike
 * @date 2026-08-02
 */
class StoreServiceImplDisableTest {

    private StoreServiceImpl storeService;
    private StoreMapper storeMapper;
    private GoodsStoreMarketSupport storeMarkets;
    private Cache<Object> cache;
    private ClerkService clerkService;

    /**
     * 初始化店铺实体的MyBatis-Plus元数据。
     */
    @BeforeAll
    static void initStoreEntityCache() {
        MapperBuilderAssistant assistant = new MapperBuilderAssistant(new MybatisConfiguration(), "");
        TableInfoHelper.initTableInfo(assistant, Store.class);
    }

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    @SuppressWarnings("unchecked")
    void setUp() {
        storeMapper = mock(StoreMapper.class);
        storeMarkets = mock(GoodsStoreMarketSupport.class);
        cache = mock(Cache.class);
        clerkService = mock(ClerkService.class);
        storeService = new StoreServiceImpl(
                storeMapper,
                mock(MemberAccountSupport.class),
                clerkService,
                storeMarkets,
                mock(GoodsSkuReadSupport.class),
                mock(StoreDetailService.class),
                mock(MessageTopicProperties.class),
                mock(LiliMessageTemplate.class),
                mock(FootprintMapper.class),
                cache
        );
    }

    /**
     * 验证禁用店铺时只触发本店商品下架。
     */
    @Test
    void disableUnderStoreGoodsOnly() {
        Store store = new Store();
        store.setId("store-1");
        when(storeMapper.selectById("store-1")).thenReturn(store);
        when(storeMapper.update(isNull(), any(Wrapper.class))).thenReturn(1);
        when(clerkService.list(any(Wrapper.class))).thenReturn(List.of());

        boolean result = storeService.disable("store-1");

        assertThat(result).isTrue();
        verify(storeMarkets).underStoreGoods("store-1");
    }
}
