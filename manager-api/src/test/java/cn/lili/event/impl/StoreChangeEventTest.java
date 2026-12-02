package cn.lili.event.impl;

import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.mapper.StoreNameSyncMapper;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

/**
 * {@link StoreChangeEvent} 与 {@link StoreNameSyncMapper} 单元测试。
 * <p>
 * 重点覆盖店铺更名同步的空值保护、单表异常隔离及表名白名单校验。
 * </p>
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@ExtendWith(MockitoExtension.class)
class StoreChangeEventTest {

    @Mock
    private StoreNameSyncMapper storeNameSyncMapper;

    /**
     * 店铺对象为空、店铺 ID 为空或店铺名为空时应直接跳过，不触发任何表更新。
     */
    @Test
    void shouldSkipWhenStoreOrFieldsBlank() {
        StoreChangeEvent event = new StoreChangeEvent(storeNameSyncMapper);

        event.storeSettingChange(null);

        Store missingId = new Store();
        missingId.setStoreName("新店名");
        event.storeSettingChange(missingId);

        Store missingName = new Store();
        missingName.setId("store-1");
        missingName.setStoreName("   ");
        event.storeSettingChange(missingName);

        verify(storeNameSyncMapper, never()).updateStoreNameSafely(anyString(), anyString(), anyString());
    }

    /**
     * 单张冗余表更新抛异常时不应中断其余表的同步。
     */
    @Test
    void shouldIsolateSingleTableFailureAndSyncRemainingTables() {
        StoreChangeEvent event = new StoreChangeEvent(storeNameSyncMapper);
        Store store = new Store();
        store.setId("store-100");
        store.setStoreName("更名后的店铺");

        List<String> syncedTables = new ArrayList<>();
        doThrow(new RuntimeException("模拟单表异常"))
                .when(storeNameSyncMapper).updateStoreNameSafely("li_order", "store-100", "更名后的店铺");
        doAnswer(invocation -> {
            syncedTables.add(invocation.getArgument(0));
            return 1;
        }).when(storeNameSyncMapper).updateStoreNameSafely(
                org.mockito.ArgumentMatchers.argThat(table -> !"li_order".equals(table)),
                org.mockito.ArgumentMatchers.eq("store-100"),
                org.mockito.ArgumentMatchers.eq("更名后的店铺"));

        event.storeSettingChange(store);

        assertEquals(20, StoreNameSyncMapper.SYNC_TABLES.size());
        assertEquals(19, syncedTables.size());
        verify(storeNameSyncMapper).updateStoreNameSafely("li_order", "store-100", "更名后的店铺");
    }

    /**
     * 非白名单表名必须被 {@link StoreNameSyncMapper#updateStoreNameSafely} 拒绝，防止动态表名注入。
     */
    @Test
    void shouldRejectNonAllowlistedTableName() {
        StoreNameSyncMapper stubMapper = (tableName, storeId, storeName) -> 1;

        assertThrows(IllegalArgumentException.class,
                () -> stubMapper.updateStoreNameSafely("li_store; DROP TABLE li_order", "store-1", "店名"));
        assertThrows(IllegalArgumentException.class,
                () -> stubMapper.updateStoreNameSafely(null, "store-1", "店名"));
        assertEquals(1, stubMapper.updateStoreNameSafely("li_order", "store-1", "店名"));
    }
}
