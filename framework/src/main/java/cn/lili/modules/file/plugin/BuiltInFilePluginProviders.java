package cn.lili.modules.file.plugin;

import cn.lili.modules.file.entity.enums.OssEnum;
import cn.lili.modules.file.plugin.impl.LocalFilePlugin;
import cn.lili.modules.system.entity.dto.OssSetting;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.util.List;

/**
 * 核心内置文件存储插件 SPI 提供者装配配置。
 * <p>
 * {@code framework} 仅保留零外部依赖的本地存储（{@code LOCAL}）作为默认回退提供者；
 * 云对象存储（MinIO / 阿里云 OSS / 华为云 OBS / 腾讯云 COS）已拆分为独立可插拔 Starter
 * （{@code lilishop-plugin-oss-cloud}），通过 Spring Boot AutoConfiguration 自动发现并注册。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Configuration
public class BuiltInFilePluginProviders {

    /**
     * 注册零外部依赖的本地文件存储插件提供者。
     *
     * @return LOCAL 提供者
     */
    @Bean
    public FilePluginProvider localFilePluginProvider() {
        return new FilePluginProvider() {
            @Override
            public String type() {
                return OssEnum.LOCAL.name();
            }

            @Override
            public FilePlugin create(OssSetting setting) {
                return new LocalFilePlugin(setting);
            }
        };
    }

    /**
     * 返回核心默认内置的文件存储插件提供者列表（仅 LOCAL），供无 Spring 容器的单元测试使用。
     *
     * @return 内置提供者列表
     */
    public static List<FilePluginProvider> defaults() {
        BuiltInFilePluginProviders config = new BuiltInFilePluginProviders();
        return List.of(config.localFilePluginProvider());
    }
}
