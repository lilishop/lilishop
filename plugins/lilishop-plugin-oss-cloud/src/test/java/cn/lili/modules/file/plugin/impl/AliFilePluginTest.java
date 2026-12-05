package cn.lili.modules.file.plugin.impl;

import cn.lili.modules.system.entity.dto.OssSetting;
import com.aliyun.oss.OSS;
import com.aliyun.oss.model.ObjectMetadata;
import org.junit.jupiter.api.Test;

import java.io.ByteArrayInputStream;
import java.io.File;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.*;

/**
 * 阿里云 OSS 插件连接复用与资源释放单元测试。
 * 验证多次上传与删除复用同一个 OSS 客户端连接池，且仅在 close() 时执行一次 shutdown。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class AliFilePluginTest {

    /**
     * 验证连续上传与删除只初始化一次 OSSClient，不触发上传期提前 shutdown，关闭后再次调用 close 幂等。
     */
    @Test
    void aliFilePluginShouldReuseClientAcrossOperationsAndShutdownOnceOnClose() {
        OssSetting setting = new OssSetting();
        setting.setAliyunOSSBucketName("demo-bucket");
        setting.setAliyunOSSEndPoint("oss-cn-beijing.aliyuncs.com");

        OSS mockClient = mock(OSS.class);
        AtomicInteger supplierCalls = new AtomicInteger(0);
        AliFilePlugin plugin = new AliFilePlugin(setting, () -> {
            supplierCalls.incrementAndGet();
            return mockClient;
        });

        String url1 = plugin.inputStreamUpload(
                new ByteArrayInputStream("abc".getBytes(StandardCharsets.UTF_8)),
                "goods/1.png",
                "image/png"
        );
        String url2 = plugin.pathUpload("/tmp/2.png", "goods/2.png");
        plugin.deleteFile(List.of("goods/1.png"));

        assertEquals("https://demo-bucket.oss-cn-beijing.aliyuncs.com/goods/1.png", url1);
        assertEquals("https://demo-bucket.oss-cn-beijing.aliyuncs.com/goods/2.png", url2);
        assertEquals(1, supplierCalls.get());
        verify(mockClient).putObject(eq("demo-bucket"), eq("goods/1.png"), any(InputStream.class), any(ObjectMetadata.class));
        verify(mockClient).putObject(eq("demo-bucket"), eq("goods/2.png"), any(File.class));
        verify(mockClient).deleteObjects(any());
        verify(mockClient, never()).shutdown();

        plugin.close();
        plugin.close();
        verify(mockClient, times(1)).shutdown();
    }
}
