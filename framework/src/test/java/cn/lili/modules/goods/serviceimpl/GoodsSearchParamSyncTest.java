package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.GoodsSearchParam;
import cn.lili.modules.goods.mapper.GoodsSearchParamMapper;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.springframework.transaction.PlatformTransactionManager;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

/**
 * syncByGoodsId：先 DELETE 再 INSERT；解析为空时只 DELETE。
 *
 * @author Mike
 * @date 2026-09-03
 */
class GoodsSearchParamSyncTest {

    /**
     * 验证参数同步先删除旧记录再插入解析出的索引参数。
     */
    @Test
    void syncByGoodsIdDeletesThenInsertsParsedIndexedRows() {
        GoodsSearchParamMapper mapper = mock(GoodsSearchParamMapper.class);
        GoodsSearchParamServiceImpl service = new GoodsSearchParamServiceImpl(
                mapper, null, null, null, null, mock(PlatformTransactionManager.class));

        String json = """
                [{"paramName":"内存","paramValue":"8G","isIndex":1,"sort":1},{"paramName":"产地","paramValue":"广东","isIndex":0}]
                """;
        service.syncByGoodsId("goods-1", json);

        InOrder inOrder = inOrder(mapper);
        inOrder.verify(mapper).delete(any(Wrapper.class));
        ArgumentCaptor<GoodsSearchParam> captor = ArgumentCaptor.forClass(GoodsSearchParam.class);
        inOrder.verify(mapper).insert(captor.capture());
        GoodsSearchParam row = captor.getValue();
        assertThat(row.getGoodsId()).isEqualTo("goods-1");
        assertThat(row.getParamName()).isEqualTo("内存");
        assertThat(row.getParamValue()).isEqualTo("8G");
        assertThat(row.getParamSort()).isEqualTo(1);
    }

    /**
     * 验证参数解析结果为空时只删除旧倒排记录。
     */
    @Test
    void syncByGoodsIdOnlyDeletesWhenParseResultIsEmpty() {
        GoodsSearchParamMapper mapper = mock(GoodsSearchParamMapper.class);
        GoodsSearchParamServiceImpl service = new GoodsSearchParamServiceImpl(
                mapper, null, null, null, null, mock(PlatformTransactionManager.class));

        service.syncByGoodsId("goods-empty", "[]");

        verify(mapper).delete(any(Wrapper.class));
        verify(mapper, never()).insert(any(GoodsSearchParam.class));
    }

    /**
     * 验证所有参数均不参与索引时只删除旧倒排记录。
     */
    @Test
    void syncByGoodsIdOnlyDeletesWhenIndexedFilterDropsAll() {
        GoodsSearchParamMapper mapper = mock(GoodsSearchParamMapper.class);
        GoodsSearchParamServiceImpl service = new GoodsSearchParamServiceImpl(
                mapper, null, null, null, null, mock(PlatformTransactionManager.class));

        String json = """
                [{"paramName":"产地","paramValue":"广东","isIndex":0}]
                """;
        service.syncByGoodsId("goods-no-index", json);

        verify(mapper).delete(any(Wrapper.class));
        verify(mapper, never()).insert(any(GoodsSearchParam.class));
    }

}
