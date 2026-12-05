package cn.lili.modules.sms.plugin;

import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.SmsSetting;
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
 * 短信服务 SPI 注册工厂（支持第三方插件自动发现与配置指纹缓存）。
 *
 * @author Bulbasaur
 * @version v1.0
 * @since 2023-02-16
 */
@Slf4j
@Component
public class SmsPluginFactory {

    /** 系统配置服务 */
    private final SettingService settingService;
    /** 已注册的短信插件提供者表（key: 大写类型标识） */
    private final Map<String, SmsPluginProvider> providers;

    /** 按配置指纹缓存的当前生效短信插件实例 */
    private volatile CachedSmsPlugin cachedPlugin;

    /**
     * 构造短信 SPI 注册工厂。
     *
     * @param settingService 系统配置服务
     * @param providerList   自动发现的短信插件提供者列表（含内置与第三方扩展）
     */
    public SmsPluginFactory(SettingService settingService, List<SmsPluginProvider> providerList) {
        this.settingService = settingService;
        Map<String, SmsPluginProvider> registry = new LinkedHashMap<>();
        if (providerList != null) {
            for (SmsPluginProvider provider : providerList) {
                if (provider == null || CharSequenceUtil.isBlank(provider.type())) {
                    continue;
                }
                String key = normalizeType(provider.type());
                SmsPluginProvider previous = registry.put(key, provider);
                if (previous != null) {
                    log.info("短信插件 [{}] 已被自定义提供者 {} 覆盖（原提供者: {}）",
                            key, provider.getClass().getName(), previous.getClass().getName());
                }
            }
        }
        this.providers = Collections.unmodifiableMap(registry);
    }

    /**
     * 获取当前生效配置对应的短信发送插件（命中配置指纹时复用缓存实例）。
     *
     * @return 短信插件实例
     */
    public SmsPlugin smsPlugin() {
        Setting setting = settingService.get(SettingEnum.SMS_SETTING.name());
        String rawSetting = setting != null ? setting.getSettingValue() : null;
        if (CharSequenceUtil.isBlank(rawSetting)) {
            throw new ServiceException(ResultCode.ERROR, "尚未配置短信服务设置");
        }

        CachedSmsPlugin current = this.cachedPlugin;
        if (current != null && Objects.equals(current.fingerprint(), rawSetting)) {
            return current.plugin();
        }

        SmsPlugin obsolete = null;
        SmsPlugin created;
        synchronized (this) {
            current = this.cachedPlugin;
            if (current != null && Objects.equals(current.fingerprint(), rawSetting)) {
                return current.plugin();
            }
            created = createPlugin(rawSetting);
            obsolete = current != null ? current.plugin() : null;
            this.cachedPlugin = new CachedSmsPlugin(rawSetting, created);
        }
        closeQuietly(obsolete);
        return created;
    }

    /**
     * 返回当前已注册的全部短信插件类型标识。
     *
     * @return 不可变类型标识集合
     */
    public Set<String> registeredTypes() {
        return providers.keySet();
    }

    /**
     * 容器销毁前释放缓存的短信插件资源。
     */
    @PreDestroy
    public void destroy() {
        CachedSmsPlugin previous;
        synchronized (this) {
            previous = this.cachedPlugin;
            this.cachedPlugin = null;
        }
        if (previous != null) {
            closeQuietly(previous.plugin());
        }
    }

    /**
     * 解析短信配置并调用匹配的 SPI 提供者构建实例。
     *
     * @param rawSetting 系统设置 JSON
     * @return 新建的短信插件实例
     */
    private SmsPlugin createPlugin(String rawSetting) {
        try {
            SmsSetting smsSetting = JSONUtil.toBean(rawSetting, SmsSetting.class);
            String typeKey = smsSetting != null ? normalizeType(smsSetting.getType()) : "";
            SmsPluginProvider provider = providers.get(typeKey);
            if (provider == null) {
                throw new ServiceException(ResultCode.ERROR, "未找到对应的短信插件: " + typeKey);
            }
            return provider.create(smsSetting);
        } catch (ServiceException e) {
            throw e;
        } catch (Exception e) {
            log.error("初始化短信插件失败", e);
            throw new ServiceException(ResultCode.ERROR, "初始化短信插件失败");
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
     * 安全关闭旧短信插件实例。
     *
     * @param plugin 旧短信插件实例
     */
    private void closeQuietly(SmsPlugin plugin) {
        if (plugin == null) {
            return;
        }
        try {
            plugin.close();
        } catch (Exception e) {
            log.warn("关闭旧短信插件实例 [{}] 失败", plugin.getClass().getSimpleName(), e);
        }
    }

    /**
     * 短信插件配置指纹缓存条目。
     *
     * @param fingerprint 配置指纹
     * @param plugin      缓存的插件实例
     * @author Bulbasaur
     * @since 2026-12-05
     */
    private record CachedSmsPlugin(String fingerprint, SmsPlugin plugin) {
    }
}
