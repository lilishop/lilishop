package cn.lili.modules.system.service;

import cn.lili.modules.system.entity.dos.Setting;
import org.springframework.cache.annotation.CacheConfig;
import org.springframework.cache.annotation.CacheEvict;
import org.springframework.cache.annotation.Cacheable;

/**
 * 配置业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:46 下午
 */
@CacheConfig(cacheNames = "{setting}")
public interface SettingService {

    /**
     * 通过key获取（带缓存）
     *
     * @param key 配置键
     * @return 配置实体
     */
    @Cacheable(key = "#key")
    Setting get(String key);

    /**
     * 根据 ID 查询配置（直查数据库）
     *
     * @param id 配置 ID
     * @return 配置实体，不存在时返回 null
     */
    Setting getById(String id);

    /**
     * 修改或新增配置并失效对应缓存
     *
     * @param setting 配置实体
     * @return 是否保存成功
     */
    @CacheEvict(key = "#setting.id")
    boolean saveUpdate(Setting setting);
}
