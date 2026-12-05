package cn.lili.modules.file.plugin;

import cn.lili.common.properties.LocalFileProperties;
import cn.lili.modules.file.plugin.impl.AliFilePlugin;
import cn.lili.modules.system.entity.dto.OssSetting;
import cn.lili.modules.system.service.SettingService;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.mock;

/**
 * 云对象存储 Starter 自动装配单元测试。
 * 验证通过 Spring Boot {@code AutoConfiguration} 引入 {@code lilishop-plugin-oss-cloud} 后，
 * 四大云存储提供者自动注册进 {@link FilePluginFactory} 并与内置 LOCAL 提供者共存。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class CloudFilePluginAutoConfigurationTest {

    private final ApplicationContextRunner contextRunner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(CloudFilePluginAutoConfiguration.class))
            .withUserConfiguration(BuiltInFilePluginProviders.class, FilePluginFactory.class)
            .withBean(SettingService.class, () -> mock(SettingService.class))
            .withBean(LocalFileProperties.class, LocalFileProperties::new);

    /**
     * 验证自动装配注册了 LOCAL + 四大云存储策略，且支持通过 createForSetting 构造独立阿里云存储实例。
     */
    @Test
    void autoConfigurationShouldRegisterAllCloudFilePluginProviders() {
        contextRunner.run(context -> {
            assertThat(context).hasSingleBean(FilePluginFactory.class);
            FilePluginFactory factory = context.getBean(FilePluginFactory.class);
            assertThat(factory.registeredTypes())
                    .containsAll(List.of("LOCAL", "MINIO", "ALI_OSS", "HUAWEI_OBS", "TENCENT_COS"));

            OssSetting aliSetting = new OssSetting();
            aliSetting.setType("ALI_OSS");
            aliSetting.setAliyunOSSBucketName("im-bucket");
            aliSetting.setAliyunOSSEndPoint("oss-cn-beijing.aliyuncs.com");
            try (FilePlugin plugin = factory.createForSetting(aliSetting)) {
                assertThat(plugin).isInstanceOf(AliFilePlugin.class);
            }
        });
    }
}
