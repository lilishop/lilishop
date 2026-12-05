package cn.lili.modules.file.plugin.impl;

import cn.lili.modules.system.entity.dto.OssSetting;
import io.minio.BucketExistsArgs;
import io.minio.MakeBucketArgs;
import io.minio.MinioClient;
import io.minio.PutObjectArgs;
import io.minio.SetBucketPolicyArgs;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.ArgumentCaptor;

import java.io.ByteArrayInputStream;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * MinIO 文件插件安全策略与流上传行为单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class MinioFilePluginTest {

    @Test
    void autoCreateBucket_appliesReadOnlyObjectPolicyWithoutAnonymousWriteOrList() throws Exception {
        MinioClient mockClient = mock(MinioClient.class);
        when(mockClient.bucketExists(any(BucketExistsArgs.class))).thenReturn(false);

        MinioFilePlugin plugin = newPlugin(mockClient);
        InputStream zeroAvailableStream = new ByteArrayInputStream("hello-chunk".getBytes(StandardCharsets.UTF_8)) {
            @Override
            public synchronized int available() {
                return 0;
            }
        };

        String url = plugin.inputStreamUpload(zeroAvailableStream, "goods/a.png", "image/png");

        assertEquals("https://cdn.example.com/lilishop/goods/a.png", url);
        verify(mockClient).makeBucket(any(MakeBucketArgs.class));

        ArgumentCaptor<SetBucketPolicyArgs> policyCaptor = ArgumentCaptor.forClass(SetBucketPolicyArgs.class);
        verify(mockClient).setBucketPolicy(policyCaptor.capture());
        String policyJson = policyCaptor.getValue().config();
        assertTrue(policyJson.contains("s3:GetObject"));
        assertTrue(policyJson.contains("arn:aws:s3:::lilishop/*"));
        assertFalse(policyJson.contains("s3:PutObject"));
        assertFalse(policyJson.contains("s3:DeleteObject"));
        assertFalse(policyJson.contains("s3:ListBucket"));

        ArgumentCaptor<PutObjectArgs> putCaptor = ArgumentCaptor.forClass(PutObjectArgs.class);
        verify(mockClient).putObject(putCaptor.capture());
        assertEquals(-1L, putCaptor.getValue().objectSize());
        assertEquals(5L * 1024 * 1024, putCaptor.getValue().partSize());
    }

    @Test
    void setBucketPolicy_rejectsAnonymousWriteOrReadWritePolicies() throws Exception {
        MinioClient mockClient = mock(MinioClient.class);

        assertThrows(IllegalArgumentException.class,
                () -> MinioFilePlugin.setBucketPolicy(mockClient, "lilishop", "read-write"));
        assertThrows(IllegalArgumentException.class,
                () -> MinioFilePlugin.setBucketPolicy(mockClient, "lilishop", "write-only"));
        verify(mockClient, never()).setBucketPolicy(any(SetBucketPolicyArgs.class));
    }

    @Test
    void pathUpload_closesFileInputStreamAfterUpload(@TempDir Path tempDir) throws Exception {
        Path file = tempDir.resolve("sample.txt");
        Files.writeString(file, "minio-file-content", StandardCharsets.UTF_8);

        MinioClient mockClient = mock(MinioClient.class);
        when(mockClient.bucketExists(any(BucketExistsArgs.class))).thenReturn(true);

        MinioFilePlugin plugin = newPlugin(mockClient);
        String url = plugin.pathUpload(file.toString(), "docs/sample.txt");

        assertEquals("https://cdn.example.com/lilishop/docs/sample.txt", url);
        verify(mockClient).putObject(any(PutObjectArgs.class));
        // Windows 下若 FileInputStream 未关闭，删除临时文件会失败
        Files.delete(file);
        assertFalse(Files.exists(file));
    }

    /**
     * 构造注入了 Mock MinioClient 的测试插件实例。
     *
     * @param mockClient 模拟 MinIO 客户端
     * @return 测试用 MinioFilePlugin 实例
     */
    private MinioFilePlugin newPlugin(MinioClient mockClient) {
        OssSetting setting = new OssSetting();
        setting.setM_endpoint("http://127.0.0.1:9000");
        setting.setM_accessKey("minioadmin");
        setting.setM_secretKey("minioadmin");
        setting.setM_bucketName("lilishop");
        setting.setM_frontUrl("https://cdn.example.com");
        return new MinioFilePlugin(setting) {
            @Override
            MinioClient createMinioClient() {
                return mockClient;
            }
        };
    }
}
