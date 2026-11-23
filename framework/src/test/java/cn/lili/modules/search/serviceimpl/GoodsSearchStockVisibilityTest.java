package cn.lili.modules.search.serviceimpl;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dto.GoodsSkuDTO;
import cn.lili.modules.goods.mapper.GoodsSearchParamMapper;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.goods.support.GoodsStockVisibilitySupport;
import cn.lili.modules.search.entity.dto.GoodsSearchDTO;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.service.SettingService;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;
import java.util.List;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 搜索、分页计数与品牌/分类/参数筛选必须在SQL中共享有货规则，不允许分页后丢弃缺货条目。
 * @author Bulbasaur
 * @since 2026-11-23
 */
class GoodsSearchStockVisibilityTest {
    /** 搜索和三个筛选聚合都收到库存条件，同时保留数据库分页总数。 */
    @Test void allCatalogQueriesReceiveStockPredicateBeforePaging() {
        var skuService=mock(GoodsSkuService.class);var skuMapper=mock(GoodsSkuMapper.class);var paramMapper=mock(GoodsSearchParamMapper.class);
        var settings=mock(SettingService.class);var setting=new Setting();setting.setSettingValue("{\"onlyInStock\":true}");
        when(settings.get("GOODS_SETTING")).thenReturn(setting);
        when(skuService.getGoodsSkuDTOByPage(any(),any())).thenReturn(new Page<GoodsSkuDTO>(1,10,42));
        var service=new GoodsSearchServiceImpl(skuService);
        ReflectionTestUtils.setField(service,"stockVisibility",new GoodsStockVisibilitySupport(settings));
        ReflectionTestUtils.setField(service,"goodsSkuMapper",skuMapper);ReflectionTestUtils.setField(service,"goodsSearchParamMapper",paramMapper);
        assertThat(service.searchGoodsByPage(new GoodsSearchDTO(),new PageVO()).getTotal()).isEqualTo(42);
        service.getSelector(new GoodsSearchDTO(),new PageVO());
        ArgumentCaptor<QueryWrapper<GoodsSkuDTO>> list=ArgumentCaptor.forClass(QueryWrapper.class),brand=ArgumentCaptor.forClass(QueryWrapper.class),category=ArgumentCaptor.forClass(QueryWrapper.class),param=ArgumentCaptor.forClass(QueryWrapper.class);
        verify(skuService).getGoodsSkuDTOByPage(any(),list.capture());verify(skuMapper).selectSelectorBrands(brand.capture());
        verify(skuMapper).selectSelectorCategoryPaths(category.capture());verify(paramMapper).selectSelectorParams(param.capture(),anyList());
        for(var query:List.of(list.getValue(),brand.getValue(),category.getValue(),param.getValue())){assertThat(query.getCustomSqlSegment()).contains("gs.quantity >","gs.market_enable");}
    }
}
