package cn.lili.modules.logistics;

import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.LogisticsSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import jakarta.annotation.PreDestroy;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * 物流服务 SPI 注册工厂（支持第三方插件自动发现与配置指纹缓存）。
 *
 * @author Bulbasaur
 * @version v1.0
 * @since 2022-06-06 11:35
 */
@Slf4j
@Component
public class LogisticsPluginFactory {

    /** 系统配置服务 */
    private final SettingService settingService;
    /** 已注册的物流插件提供者表（key: 大写类型标识） */
    private final Map<String, LogisticsPluginProvider> providers;

    /** 按配置指纹缓存的当前生效物流插件实例 */
    private volatile CachedLogisticsPlugin cachedPlugin;

    /**
     * 构造物流服务 SPI 注册工厂。
     *
     * @param settingService 系统配置服务
     * @param providerList   自动发现的物流插件提供者列表（含内置与第三方扩展）
     */
    public LogisticsPluginFactory(SettingService settingService, List<LogisticsPluginProvider> providerList) {
        this.settingService = settingService;
        Map<String, LogisticsPluginProvider> registry = new LinkedHashMap<>();
        if (providerList != null) {
            for (LogisticsPluginProvider provider : providerList) {
                if (provider == null || CharSequenceUtil.isBlank(provider.type())) {
                    continue;
                }
                String key = normalizeType(provider.type());
                LogisticsPluginProvider previous = registry.put(key, provider);
                if (previous != null) {
                    log.info("物流插件 [{}] 已被自定义提供者 {} 覆盖（原提供者: {}）",
                            key, provider.getClass().getName(), previous.getClass().getName());
                }
            }
        }
        this.providers = Collections.unmodifiableMap(registry);
    }

    /**
     * 获取当前生效配置对应的物流插件实例（保留历史方法名兼容既有调用方）。
     *
     * @return 物流插件实例
     */
    public LogisticsPlugin filePlugin() {
        return logisticsPlugin();
    }

    /**
     * 获取当前生效配置对应的物流插件实例（命中配置指纹时复用缓存实例）。
     *
     * @return 物流插件实例
     */
    public LogisticsPlugin logisticsPlugin() {
        Setting setting = settingService.get(SettingEnum.LOGISTICS_SETTING.name());
        String rawSetting = setting != null ? setting.getSettingValue() : null;
        if (CharSequenceUtil.isBlank(rawSetting)) {
            throw new ServiceException(ResultCode.LOGISTICS_NOT_SETTING);
        }

        CachedLogisticsPlugin current = this.cachedPlugin;
        if (current != null && Objects.equals(current.fingerprint(), rawSetting)) {
            return current.plugin();
        }

        LogisticsPlugin obsolete = null;
        LogisticsPlugin created;
        synchronized (this) {
            current = this.cachedPlugin;
            if (current != null && Objects.equals(current.fingerprint(), rawSetting)) {
                return current.plugin();
            }
            created = createPlugin(rawSetting);
            obsolete = current != null ? current.plugin() : null;
            this.cachedPlugin = new CachedLogisticsPlugin(rawSetting, created);
        }
        closeQuietly(obsolete);
        return created;
    }

    /**
     * 返回当前已注册的全部物流插件类型标识。
     *
     * @return 不可变类型标识集合
     */
    public Set<String> registeredTypes() {
        return providers.keySet();
    }

    /**
     * 容器销毁前释放缓存的物流插件资源。
     */
    @PreDestroy
    public void destroy() {
        CachedLogisticsPlugin previous;
        synchronized (this) {
            previous = this.cachedPlugin;
            this.cachedPlugin = null;
        }
        if (previous != null) {
            closeQuietly(previous.plugin());
        }
    }

    /**
     * 解析物流配置并调用匹配的 SPI 提供者构建实例。
     *
     * @param rawSetting 系统设置 JSON
     * @return 新建的物流插件实例
     */
    private LogisticsPlugin createPlugin(String rawSetting) {
        try {
            LogisticsSetting logisticsSetting = JSONUtil.toBean(rawSetting, LogisticsSetting.class);
            String typeKey = logisticsSetting != null ? normalizeType(logisticsSetting.getType()) : "";
            LogisticsPluginProvider provider = providers.get(typeKey);
            if (provider == null) {
                throw new ServiceException(ResultCode.ORDER_LOGISTICS_ERROR,
                        "未找到对应的物流插件: " + typeKey);
            }
            return provider.create(logisticsSetting);
        } catch (ServiceException e) {
            throw e;
        } catch (Exception e) {
            log.error("初始化物流插件失败", e);
            throw new ServiceException(ResultCode.ORDER_LOGISTICS_ERROR, "初始化物流插件失败");
        }
    }

    /**
     * 归一化插件类型编码为大写去空白字符串。
     *
     * @param type 原始类型编码
     * @return 归一化后的类型编码
     */
    private String normalizeType(String type) {
        return CharSequenceUtil.trim(CharSequenceUtil.nullToEmpty(type)).toUpperCase(Locale.ROOT);
    }

    /**
     * 安全关闭旧物流插件实例。
     *
     * @param plugin 旧物流插件实例
     */
    private void closeQuietly(LogisticsPlugin plugin) {
        if (plugin == null) {
            return;
        }
        try {
            plugin.close();
        } catch (Exception e) {
            log.warn("关闭旧物流插件实例 [{}] 失败", plugin.getClass().getSimpleName(), e);
        }
    }

    /**
     * 物流插件配置指纹缓存条目。
     *
     * @param fingerprint 配置指纹
     * @param plugin      缓存的插件实例
     * @author Bulbasaur
     * @since 2026-12-05
     */
    private record CachedLogisticsPlugin(String fingerprint, LogisticsPlugin plugin) {
    }
}
