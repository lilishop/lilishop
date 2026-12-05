package cn.lili.modules.file.plugin;

import cn.lili.modules.system.entity.dto.OssSetting;

/**
 * 文件存储插件 SPI 提供者接口。
 * <p>
 * 外部模块只需实现本接口并注册为 Spring Bean，即可零入侵接入新的对象存储（如 AWS S3、Cloudflare R2、七牛云），
 * 无需修改 {@code OssEnum} 或 {@link FilePluginFactory} 核心代码。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public interface FilePluginProvider {

    /**
     * 返回当前提供者支持的存储类型标识（不区分大小写，如 {@code LOCAL}、{@code MINIO}、{@code AWS_S3}）。
     *
     * @return 存储类型标识
     */
    String type();

    /**
     * 根据当前生效的对象存储配置创建 {@link FilePlugin} 实例。
     * 工厂会按配置指纹缓存返回实例，配置变更或停机时自动调用 {@link FilePlugin#close()} 释放连接池。
     *
     * @param setting 对象存储配置
     * @return 文件存储插件实例
     */
    FilePlugin create(OssSetting setting);
}
