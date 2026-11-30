package cn.lili.modules.system.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.mapper.SettingMapper;
import cn.lili.modules.system.service.SettingService;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 配置业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:52 下午
 */
@Service
@RequiredArgsConstructor
public class SettingServiceImpl implements SettingService {

    /** 系统设置存储层 */
    private final SettingMapper settingMapper;
    /** 缓存服务 */
    private final Cache<String> cache;

    @Override
    public Setting get(String key) {
        return settingMapper.selectById(key);
    }

    @Override
    public Setting getById(String id) {
        return settingMapper.selectById(id);
    }

    @Override
    public boolean saveUpdate(Setting setting) {
        boolean result = settingMapper.selectById(setting.getId()) == null
                ? settingMapper.insert(setting) > 0
                : settingMapper.updateById(setting) > 0;
        if (result) {
            //删除设置缓存，保证保存即时生效
            cache.remove(CachePrefix.SETTING.getPrefix(setting.getId()));
        }
        return result;
    }
}
