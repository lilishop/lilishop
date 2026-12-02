package cn.lili.event.impl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.event.StoreSettingChangeEvent;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.mapper.StoreNameSyncMapper;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

/**
 * 店铺名称修改同步对应场景。
 * <p>
 * 通过白名单表同步 Mapper 逐表刷新冗余的 {@code store_name}，单表异常隔离并记录告警日志，
 * 避免反向耦合多个业务服务并阻断其余表同步。
 * </p>
 *
 * @author ftyy
 * @since 2023/4/24
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class StoreChangeEvent implements StoreSettingChangeEvent {

    /** 店铺名称冗余字段同步数据访问层 */
    private final StoreNameSyncMapper storeNameSyncMapper;

    /**
     * 店铺名称修改后，逐表同步更新关联业务表中的冗余店铺名称。
     *
     * @param store 店铺信息
     */
    @Override
    public void storeSettingChange(Store store) {
        if (store == null || CharSequenceUtil.isBlank(store.getId()) || CharSequenceUtil.isBlank(store.getStoreName())) {
            return;
        }
        String storeId = store.getId();
        String storeName = store.getStoreName();
        for (String table : StoreNameSyncMapper.SYNC_TABLES) {
            try {
                storeNameSyncMapper.updateStoreNameSafely(table, storeId, storeName);
            } catch (Exception e) {
                log.error("同步店铺名称失败，table={}, storeId={}, storeName={}", table, storeId, storeName, e);
            }
        }
    }
}
