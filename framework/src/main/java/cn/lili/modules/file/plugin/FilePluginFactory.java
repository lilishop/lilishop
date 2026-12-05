package cn.lili.modules.file.plugin;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.LocalFileProperties;
import cn.lili.modules.file.entity.enums.OssEnum;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.OssSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import com.alibaba.fastjson2.JSON;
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
 * 文件存储服务 SPI 注册工厂（支持第三方插件自动发现与配置指纹缓存）。
 * <p>
 * 1. 自动收集 Spring 容器中所有 {@link FilePluginProvider} Bean，按类型标识大小写无关路由，无需修改枚举或 switch；<br>
 * 2. 按当前生效配置指纹缓存 {@link FilePlugin} 实例，避免每次上传重复解析配置与重建底层连接池；<br>
 * 3. 配置变更或容器销毁时安全调用旧实例 {@link FilePlugin#close()} 释放连接池资源。
 *
 * @author Chopper
 * @version v1.0
 * 2022-06-06 11:35
 */
@Slf4j
@Component
public class FilePluginFactory {

    /** 系统设置服务 */
    private final SettingService settingService;
    /** 本地文件存储配置 */
    private final LocalFileProperties localFileProperties;
    /** 已注册的文件存储插件提供者表（key: 大写类型标识） */
    private final Map<String, FilePluginProvider> providers;

    /** 按配置指纹缓存的当前生效插件实例 */
    private volatile CachedPlugin cachedPlugin;

    /**
     * 构造文件存储 SPI 注册工厂。
     *
     * @param settingService      系统设置服务
     * @param localFileProperties 本地文件存储默认配置
     * @param providerList        自动发现的插件提供者列表（含内置与第三方扩展）
     */
    public FilePluginFactory(
            SettingService settingService,
            LocalFileProperties localFileProperties,
            List<FilePluginProvider> providerList) {
        this.settingService = settingService;
        this.localFileProperties = localFileProperties;
        Map<String, FilePluginProvider> registry = new LinkedHashMap<>();
        if (providerList != null) {
            for (FilePluginProvider provider : providerList) {
                if (provider == null || CharSequenceUtil.isBlank(provider.type())) {
                    continue;
                }
                String key = normalizeType(provider.type());
                FilePluginProvider previous = registry.put(key, provider);
                if (previous != null) {
                    log.info("文件存储插件 [{}] 已被自定义提供者 {} 覆盖（原提供者: {}）",
                            key, provider.getClass().getName(), previous.getClass().getName());
                }
            }
        }
        this.providers = Collections.unmodifiableMap(registry);
    }

    /**
     * 获取当前生效配置对应的文件存储插件实例（命中配置指纹时直接复用缓存实例）。
     *
     * @return 文件存储插件
     */
    public FilePlugin filePlugin() {
        Setting setting = settingService.get(SettingEnum.OSS_SETTING.name());
        String rawSetting = setting != null ? setting.getSettingValue() : null;
        String fingerprint = buildFingerprint(rawSetting);

        CachedPlugin current = this.cachedPlugin;
        if (current != null && Objects.equals(current.fingerprint(), fingerprint)) {
            return current.plugin();
        }

        FilePlugin obsolete = null;
        FilePlugin created;
        synchronized (this) {
            current = this.cachedPlugin;
            if (current != null && Objects.equals(current.fingerprint(), fingerprint)) {
                return current.plugin();
            }
            created = createPlugin(rawSetting);
            obsolete = current != null ? current.plugin() : null;
            this.cachedPlugin = new CachedPlugin(fingerprint, created);
        }
        closeQuietly(obsolete);
        return created;
    }

    /**
     * 使用调用方显式传入的独立对象存储配置创建插件实例（例如客服专用隔离桶，不读写全局 OSS_SETTING 缓存）。
     * 调用方应在操作结束后通过 {@link FilePlugin#close()} 或 try-with-resources 释放资源。
     *
     * @param ossSetting 独立对象存储配置
     * @return 对应策略的新建文件存储插件实例
     */
    public FilePlugin createForSetting(OssSetting ossSetting) {
        if (ossSetting == null) {
            throw new ServiceException(ResultCode.OSS_EXCEPTION_ERROR, "对象存储配置不能为空");
        }
        String typeKey = normalizeType(ossSetting.getType());
        if (OssEnum.LOCAL.name().equals(typeKey)) {
            fillLocalDefault(ossSetting);
        }
        FilePluginProvider provider = providers.get(typeKey);
        if (provider == null) {
            throw new ServiceException(ResultCode.OSS_EXCEPTION_ERROR,
                    "未找到对应的文件存储插件: " + typeKey);
        }
        return provider.create(ossSetting);
    }

    /**
     * 返回当前已注册的全部文件存储插件类型标识（用于监控、诊断与扩展发现）。
     *
     * @return 不可变类型标识集合
     */
    public Set<String> registeredTypes() {
        return providers.keySet();
    }

    /**
     * 容器停机前关闭缓存的文件存储插件，释放底层 HTTP 连接池。
     */
    @PreDestroy
    public void destroy() {
        CachedPlugin previous;
        synchronized (this) {
            previous = this.cachedPlugin;
            this.cachedPlugin = null;
        }
        if (previous != null) {
            closeQuietly(previous.plugin());
        }
    }

    /**
     * 根据系统设置 JSON 解析配置并调用匹配的 SPI 提供者构建插件实例。
     *
     * @param rawSetting 系统设置 JSON 字符串（为空时回退本地存储默认配置）
     * @return 新建的文件存储插件实例
     */
    private FilePlugin createPlugin(String rawSetting) {
        try {
            OssSetting ossSetting;
            if (CharSequenceUtil.isBlank(rawSetting)) {
                ossSetting = createDefaultLocalSetting();
            } else {
                ossSetting = JSON.parseObject(rawSetting, OssSetting.class);
                if (ossSetting == null) {
                    ossSetting = createDefaultLocalSetting();
                }
            }
            String typeKey = normalizeType(ossSetting.getType());
            if (OssEnum.LOCAL.name().equals(typeKey)) {
                fillLocalDefault(ossSetting);
            }
            FilePluginProvider provider = providers.get(typeKey);
            if (provider == null) {
                throw new ServiceException(ResultCode.OSS_EXCEPTION_ERROR,
                        "未找到对应的文件存储插件: " + typeKey);
            }
            return provider.create(ossSetting);
        } catch (ServiceException e) {
            throw e;
        } catch (Exception e) {
            log.error("初始化文件存储插件失败", e);
            throw new ServiceException(ResultCode.OSS_EXCEPTION_ERROR, "初始化文件存储插件失败");
        }
    }

    /**
     * 构造配置指纹，确保系统设置或本地目录默认前缀变更时自动失效缓存。
     *
     * @param rawSetting 系统设置原始 JSON
     * @return 配置指纹
     */
    private String buildFingerprint(String rawSetting) {
        String localPath = localFileProperties != null ? CharSequenceUtil.nullToEmpty(localFileProperties.getPath()) : "";
        String localPrefix = localFileProperties != null ? CharSequenceUtil.nullToEmpty(localFileProperties.getUrlPrefix()) : "";
        return CharSequenceUtil.nullToEmpty(rawSetting) + "|" + localPath + "|" + localPrefix;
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
     * 构建缺省本地文件存储配置。
     *
     * @return 本地存储配置
     */
    private OssSetting createDefaultLocalSetting() {
        OssSetting ossSetting = new OssSetting();
        ossSetting.setType(OssEnum.LOCAL.name());
        fillLocalDefault(ossSetting);
        return ossSetting;
    }

    /**
     * 为本地存储补齐默认落盘目录与访问 URL 前缀。
     *
     * @param ossSetting 待补齐的对象存储配置
     */
    private void fillLocalDefault(OssSetting ossSetting) {
        if (localFileProperties == null) {
            return;
        }
        if (CharSequenceUtil.isBlank(ossSetting.getLocalFilePath())) {
            ossSetting.setLocalFilePath(localFileProperties.getPath());
        }
        if (CharSequenceUtil.isBlank(ossSetting.getLocalFileUrlPrefix())) {
            ossSetting.setLocalFileUrlPrefix(localFileProperties.getUrlPrefix());
        }
    }

    /**
     * 安全关闭旧插件实例，避免资源释放异常影响主流程。
     *
     * @param plugin 旧插件实例
     */
    private void closeQuietly(FilePlugin plugin) {
        if (plugin == null) {
            return;
        }
        try {
            plugin.close();
        } catch (Exception e) {
            log.warn("关闭旧文件存储插件实例 [{}] 失败", plugin.getClass().getSimpleName(), e);
        }
    }

    /**
     * 文件存储插件配置指纹缓存条目。
     *
     * @param fingerprint 配置指纹
     * @param plugin      缓存的插件实例
     * @author Bulbasaur
     * @since 2026-12-05
     */
    private record CachedPlugin(String fingerprint, FilePlugin plugin) {
    }
}
