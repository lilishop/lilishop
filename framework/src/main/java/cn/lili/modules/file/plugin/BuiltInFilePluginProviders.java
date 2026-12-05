package cn.lili.modules.file.plugin;

import cn.lili.modules.file.entity.enums.OssEnum;
import cn.lili.modules.file.plugin.impl.AliFilePlugin;
import cn.lili.modules.file.plugin.impl.HuaweiFilePlugin;
import cn.lili.modules.file.plugin.impl.LocalFilePlugin;
import cn.lili.modules.file.plugin.impl.MinioFilePlugin;
import cn.lili.modules.file.plugin.impl.TencentFilePlugin;
import cn.lili.modules.system.entity.dto.OssSetting;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.util.List;
import java.util.function.Function;

/**
 * 内置文件存储插件 SPI 提供者装配配置。
 * 统一将 LOCAL、MINIO、ALI_OSS、HUAWEI_OBS、TENCENT_COS 注册为 {@link FilePluginProvider} Bean，
 * 供 {@link FilePluginFactory} 自动发现并与外部第三方扩展插件平等路由。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Configuration
public class BuiltInFilePluginProviders {

    /**
     * 注册本地文件存储插件提供者。
     *
     * @return LOCAL 提供者
     */
    @Bean
    public FilePluginProvider localFilePluginProvider() {
        return provider(OssEnum.LOCAL.name(), LocalFilePlugin::new);
    }

    /**
     * 注册 MinIO 文件存储插件提供者。
     *
     * @return MINIO 提供者
     */
    @Bean
    public FilePluginProvider minioFilePluginProvider() {
        return provider(OssEnum.MINIO.name(), MinioFilePlugin::new);
    }

    /**
     * 注册阿里云 OSS 文件存储插件提供者。
     *
     * @return ALI_OSS 提供者
     */
    @Bean
    public FilePluginProvider aliFilePluginProvider() {
        return provider(OssEnum.ALI_OSS.name(), AliFilePlugin::new);
    }

    /**
     * 注册华为云 OBS 文件存储插件提供者。
     *
     * @return HUAWEI_OBS 提供者
     */
    @Bean
    public FilePluginProvider huaweiFilePluginProvider() {
        return provider(OssEnum.HUAWEI_OBS.name(), HuaweiFilePlugin::new);
    }

    /**
     * 注册腾讯云 COS 文件存储插件提供者。
     *
     * @return TENCENT_COS 提供者
     */
    @Bean
    public FilePluginProvider tencentFilePluginProvider() {
        return provider(OssEnum.TENCENT_COS.name(), TencentFilePlugin::new);
    }

    /**
     * 返回全部内置文件存储插件提供者列表，供无 Spring 容器的单元测试直接构造工厂使用。
     *
     * @return 内置提供者列表
     */
    public static List<FilePluginProvider> defaults() {
        BuiltInFilePluginProviders config = new BuiltInFilePluginProviders();
        return List.of(
                config.localFilePluginProvider(),
                config.minioFilePluginProvider(),
                config.aliFilePluginProvider(),
                config.huaweiFilePluginProvider(),
                config.tencentFilePluginProvider()
        );
    }

    /**
     * 按类型编码与构造器快速构建提供者实例。
     *
     * @param type    存储类型编码
     * @param creator 实例构造函数
     * @return 文件存储插件提供者
     */
    private static FilePluginProvider provider(String type, Function<OssSetting, FilePlugin> creator) {
        return new FilePluginProvider() {
            @Override
            public String type() {
                return type;
            }

            @Override
            public FilePlugin create(OssSetting setting) {
                return creator.apply(setting);
            }
        };
    }
}
