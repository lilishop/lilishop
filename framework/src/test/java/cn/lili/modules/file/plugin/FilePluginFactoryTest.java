package cn.lili.modules.file.plugin;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.LocalFileProperties;
import cn.lili.modules.file.entity.enums.OssEnum;
import cn.lili.modules.file.plugin.impl.LocalFilePlugin;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.OssSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.ByteArrayInputStream;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 文件存储 SPI 注册工厂单元测试（覆盖默认本地回退、配置指纹缓存、淘汰关闭与第三方自定义 SPI 扩展）。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class FilePluginFactoryTest {

    @TempDir
    Path tempDir;

    /**
     * 验证缺少对象存储配置时回退本地文件存储并复用同一缓存实例。
     */
    @Test
    void filePluginShouldUseLocalStorageWhenOssSettingMissing() throws Exception {
        SettingService settingService = mock(SettingService.class);
        when(settingService.get(SettingEnum.OSS_SETTING.name())).thenReturn(null);

        LocalFileProperties localFileProperties = new LocalFileProperties();
        localFileProperties.setPath(tempDir.toString());
        localFileProperties.setUrlPrefix("/files");

        FilePluginFactory factory = new FilePluginFactory(
                settingService,
                localFileProperties,
                BuiltInFilePluginProviders.defaults()
        );

        FilePlugin plugin = factory.filePlugin();
        assertSame(plugin, factory.filePlugin());
        String url = plugin.inputStreamUpload(
                new ByteArrayInputStream("default".getBytes(StandardCharsets.UTF_8)),
                "default/a.txt",
                "text/plain"
        );

        assertInstanceOf(LocalFilePlugin.class, plugin);
        assertEquals("/files/default/a.txt", url);
        assertEquals("default", Files.readString(tempDir.resolve("default/a.txt")));
        assertTrue(factory.registeredTypes().containsAll(List.of("LOCAL", "MINIO", "ALI_OSS", "HUAWEI_OBS", "TENCENT_COS")));
    }

    /**
     * 验证无需修改 OssEnum 即可通过 FilePluginProvider 接入第三方存储，且配置变更时自动重建并关闭旧实例。
     */
    @Test
    void filePluginFactoryShouldDiscoverCustomSpiProviderAndCloseEvictedInstance() {
        SettingService settingService = mock(SettingService.class);
        Setting v1 = new Setting();
        v1.setSettingValue("{\"type\":\"AWS_S3\",\"extra\":{\"bucket\":\"b1\"}}");
        Setting v2 = new Setting();
        v2.setSettingValue("{\"type\":\"AWS_S3\",\"extra\":{\"bucket\":\"b2\"}}");
        when(settingService.get(SettingEnum.OSS_SETTING.name())).thenReturn(v1, v1, v2);

        AtomicInteger createCount = new AtomicInteger(0);
        AtomicInteger closeCount = new AtomicInteger(0);
        FilePluginProvider s3Provider = new FilePluginProvider() {
            @Override
            public String type() {
                return "aws_s3";
            }

            @Override
            public FilePlugin create(OssSetting setting) {
                createCount.incrementAndGet();
                String bucket = String.valueOf(setting.getExtra().get("bucket"));
                return new FilePlugin() {
                    @Override
                    public OssEnum pluginName() {
                        return null;
                    }

                    @Override
                    public String pluginType() {
                        return "AWS_S3";
                    }

                    @Override
                    public String pathUpload(String filePath, String key) {
                        return "s3://" + bucket + "/" + key;
                    }

                    @Override
                    public String inputStreamUpload(InputStream inputStream, String key, String contentType) {
                        return "s3://" + bucket + "/" + key;
                    }

                    @Override
                    public void deleteFile(List<String> key) {
                    }

                    @Override
                    public void close() {
                        closeCount.incrementAndGet();
                    }
                };
            }
        };

        List<FilePluginProvider> providers = new ArrayList<>(BuiltInFilePluginProviders.defaults());
        providers.add(s3Provider);
        FilePluginFactory factory = new FilePluginFactory(settingService, new LocalFileProperties(), providers);

        FilePlugin first = factory.filePlugin();
        FilePlugin second = factory.filePlugin();
        assertSame(first, second);
        assertEquals(1, createCount.get());
        assertEquals("s3://b1/a.png", first.pathUpload("/tmp/a.png", "a.png"));
        assertEquals("AWS_S3", first.pluginType());

        FilePlugin third = factory.filePlugin();
        assertNotSame(first, third);
        assertEquals(2, createCount.get());
        assertEquals(1, closeCount.get());
        assertEquals("s3://b2/a.png", third.pathUpload("/tmp/a.png", "a.png"));

        factory.destroy();
        assertEquals(2, closeCount.get());
    }

    /**
     * 验证未注册存储类型时抛出带明确错误码和说明的 ServiceException。
     */
    @Test
    void filePluginFactoryShouldRejectUnknownStorageTypeWithExplicitError() {
        SettingService settingService = mock(SettingService.class);
        Setting unknown = new Setting();
        unknown.setSettingValue("{\"type\":\"UNKNOWN_CLOUD\"}");
        when(settingService.get(SettingEnum.OSS_SETTING.name())).thenReturn(unknown);

        FilePluginFactory factory = new FilePluginFactory(
                settingService,
                new LocalFileProperties(),
                BuiltInFilePluginProviders.defaults()
        );

        ServiceException ex = assertThrows(ServiceException.class, factory::filePlugin);
        assertEquals(ResultCode.OSS_EXCEPTION_ERROR, ex.getResultCode());
        assertTrue(ex.getMsg().contains("UNKNOWN_CLOUD"));
    }
}
