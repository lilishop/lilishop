package cn.lili.modules.file.plugin;

import cn.lili.modules.file.entity.enums.OssEnum;
import cn.lili.modules.file.plugin.impl.AliFilePlugin;
import cn.lili.modules.file.plugin.impl.HuaweiFilePlugin;
import cn.lili.modules.file.plugin.impl.MinioFilePlugin;
import cn.lili.modules.file.plugin.impl.TencentFilePlugin;
import cn.lili.modules.system.entity.dto.OssSetting;
import org.springframework.boot.autoconfigure.AutoConfiguration;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.context.annotation.Bean;

import java.util.List;
import java.util.function.Function;

/**
 * 云对象存储插件 Starter 自动装配配置（通过 Spring Boot {@code AutoConfiguration.imports} 自动生效）。
 * <p>
 * 引入 {@code lilishop-plugin-oss-cloud} 依赖后自动向 {@link FilePluginFactory} 注册
 * MinIO、阿里云 OSS、华为云 OBS 与腾讯云 COS 四种云存储 SPI 提供者；
 * 若部署方仅需本地存储或自研 S3/R2 插件，移除该 Starter 依赖即可零改动瘦身。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@AutoConfiguration
public class CloudFilePluginAutoConfiguration {

    /**
     * 注册 MinIO 文件存储插件提供者。
     *
     * @return MINIO 提供者
     */
    @Bean
    @ConditionalOnMissingBean(name = "minioFilePluginProvider")
    public FilePluginProvider minioFilePluginProvider() {
        return provider(OssEnum.MINIO.name(), MinioFilePlugin::new);
    }

    /**
     * 注册阿里云 OSS 文件存储插件提供者。
     *
     * @return ALI_OSS 提供者
     */
    @Bean
    @ConditionalOnMissingBean(name = "aliFilePluginProvider")
    public FilePluginProvider aliFilePluginProvider() {
        return provider(OssEnum.ALI_OSS.name(), AliFilePlugin::new);
    }

    /**
     * 注册华为云 OBS 文件存储插件提供者。
     *
     * @return HUAWEI_OBS 提供者
     */
    @Bean
    @ConditionalOnMissingBean(name = "huaweiFilePluginProvider")
    public FilePluginProvider huaweiFilePluginProvider() {
        return provider(OssEnum.HUAWEI_OBS.name(), HuaweiFilePlugin::new);
    }

    /**
     * 注册腾讯云 COS 文件存储插件提供者。
     *
     * @return TENCENT_COS 提供者
     */
    @Bean
    @ConditionalOnMissingBean(name = "tencentFilePluginProvider")
    public FilePluginProvider tencentFilePluginProvider() {
        return provider(OssEnum.TENCENT_COS.name(), TencentFilePlugin::new);
    }

    /**
     * 返回本 Starter 提供的全部云对象存储 SPI 提供者列表，便于非容器场景测试使用。
     *
     * @return 云对象存储提供者列表
     */
    public static List<FilePluginProvider> defaults() {
        CloudFilePluginAutoConfiguration config = new CloudFilePluginAutoConfiguration();
        return List.of(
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
