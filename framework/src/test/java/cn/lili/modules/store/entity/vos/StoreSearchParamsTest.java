package cn.lili.modules.store.entity.vos;

import cn.lili.modules.store.entity.enums.StoreStatusEnum;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * 店铺搜索参数查询条件构造单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-08
 */
class StoreSearchParamsTest {

    /** 验证自定义店铺列表查询始终过滤逻辑删除记录，避免已删测试店铺透出。 */
    @Test
    void queryWrapperAlwaysFiltersSoftDeletedStores() {
        StoreSearchParams params = new StoreSearchParams();
        params.setStoreDisable(StoreStatusEnum.OPEN.name());

        QueryWrapper<StoreVO> wrapper = params.queryWrapper();
        String sqlSegment = wrapper.getSqlSegment();

        assertTrue(sqlSegment.contains("s.delete_flag"), "查询条件必须包含逻辑删除过滤");
        assertTrue(sqlSegment.contains("s.store_disable"), "查询条件必须包含店铺状态过滤");
        assertEquals(Boolean.FALSE, wrapper.getParamNameValuePairs().get("MPGENVAL1"));
        assertEquals(StoreStatusEnum.OPEN.name(), wrapper.getParamNameValuePairs().get("MPGENVAL2"));
    }

    /** 验证未指定状态时默认仅筛选营业中与已关闭店铺，仍保留逻辑删除过滤。 */
    @Test
    void queryWrapperDefaultsToOpenOrClosedAndNotDeleted() {
        StoreSearchParams params = new StoreSearchParams();

        QueryWrapper<StoreVO> wrapper = params.queryWrapper();
        String sqlSegment = wrapper.getSqlSegment();

        assertTrue(sqlSegment.contains("s.delete_flag"));
        assertTrue(sqlSegment.contains("s.store_disable"));
        assertEquals(Boolean.FALSE, wrapper.getParamNameValuePairs().get("MPGENVAL1"));
    }
}
