package cn.lili.modules.file.plugin.impl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.file.entity.enums.OssEnum;
import cn.lili.modules.file.plugin.FilePlugin;
import cn.lili.modules.system.entity.dto.OssSetting;
import io.minio.BucketExistsArgs;
import io.minio.MakeBucketArgs;
import io.minio.MinioClient;
import io.minio.PutObjectArgs;
import io.minio.RemoveObjectsArgs;
import io.minio.Result;
import io.minio.SetBucketPolicyArgs;
import io.minio.messages.DeleteError;
import io.minio.messages.DeleteObject;
import lombok.extern.slf4j.Slf4j;

import java.io.FileInputStream;
import java.io.InputStream;
import java.util.List;
import java.util.stream.Collectors;

/**
 * MINIO文件插件
 * <p>
 * 自动建桶时默认仅授予匿名对象只读策略（{@code s3:GetObject}），禁止匿名列举、写入或删除对象；
 * 上传与删除均通过服务端配置的访问凭证执行。
 *
 * @author liushuai(liushuai711 @ gmail.com)
 * @version v4.0
 * @since 2022/6/6 17:45
 */
@Slf4j
public class MinioFilePlugin implements FilePlugin {

    /** 桶名占位符 */
    private static final String BUCKET_PARAM = "${bucket}";

    /** 未知流长度标识（交由 MinIO SDK 按分片大小流式上传，避免 available() 截断分块流） */
    private static final long UNKNOWN_OBJECT_SIZE = -1L;

    /** 分片上传块大小（5 MiB，MinIO 最小分片阈值） */
    private static final long PART_SIZE = 5L * 1024 * 1024;

    /**
     * bucket权限-仅对象公开只读（禁止匿名 ListBucket、PutObject、DeleteObject）
     */
    private static final String READ_ONLY = "{\"Version\":\"2012-10-17\",\"Statement\":[{\"Effect\":\"Allow\",\"Principal\":{\"AWS\":[\"*\"]},\"Action\":[\"s3:GetObject\"],\"Resource\":[\"arn:aws:s3:::" + BUCKET_PARAM + "/*\"]}]}";

    private final OssSetting ossSetting;

    private volatile MinioClient minioClient;

    public MinioFilePlugin(OssSetting ossSetting) {
        this.ossSetting = ossSetting;
    }

    @Override
    public OssEnum pluginName() {
        return OssEnum.MINIO;
    }

    @Override
    public String pathUpload(String filePath, String key) {
        try (InputStream inputStream = new FileInputStream(filePath)) {
            return this.inputStreamUpload(inputStream, key);
        } catch (ServiceException e) {
            throw e;
        } catch (Exception e) {
            throw new ServiceException(ResultCode.OSS_DELETE_ERROR, e.getMessage());
        }
    }

    @Override
    public String inputStreamUpload(InputStream inputStream, String key, String contentType) {
        String bucket = "";
        try {
            MinioClient client = getOssClient();
            bucket = ossSetting.getM_bucketName();
            PutObjectArgs putObjectArgs = PutObjectArgs.builder()
                    .bucket(bucket)
                    .stream(inputStream, UNKNOWN_OBJECT_SIZE, PART_SIZE)
                    .object(key)
                    .contentType(contentType)
                    .build();
            client.putObject(putObjectArgs);
        } catch (ServiceException e) {
            throw e;
        } catch (Exception e) {
            log.error("MinIO 文件上传失败, key={}", key, e);
            throw new ServiceException(ResultCode.OSS_DELETE_ERROR, e.getMessage());
        }
        // 拼接出可访问的 URL 地址
        return ossSetting.getM_frontUrl() + "/" + bucket + "/" + key;
    }

    @Override
    public void deleteFile(List<String> key) {
        if (key == null || key.isEmpty()) {
            return;
        }
        MinioClient ossClient = getOssClient();
        List<DeleteObject> objectList = key.stream().map(DeleteObject::new).collect(Collectors.toList());
        Iterable<Result<DeleteError>> results =
                ossClient.removeObjects(RemoveObjectsArgs.builder().objects(objectList).bucket(ossSetting.getM_bucketName()).build());
        for (Result<DeleteError> result : results) {
            try {
                DeleteError error = result.get();
                log.error("Error in deleting object {}; {}", error.objectName(), error.message());
            } catch (Exception e) {
                log.error("Error in deleting object {}", e.getMessage());
            }
        }
    }

    /**
     * 更新桶权限策略（仅允许公开只读或私有，禁止匿名写入与删除策略）。
     *
     * @param client MinIO 客户端
     * @param bucket 桶名称
     * @param policy 权限策略，仅支持 {@code read-only} 或 {@code none}
     * @throws Exception MinIO 策略设置异常或非法策略参数异常
     */
    public static void setBucketPolicy(MinioClient client, String bucket, String policy) throws Exception {
        if (policy == null || "none".equals(policy)) {
            return;
        }
        if ("read-only".equals(policy)) {
            client.setBucketPolicy(SetBucketPolicyArgs.builder()
                    .bucket(bucket)
                    .config(READ_ONLY.replace(BUCKET_PARAM, bucket))
                    .build());
            return;
        }
        if ("write-only".equals(policy) || "read-write".equals(policy)) {
            throw new IllegalArgumentException("禁止为 MinIO 桶配置匿名写入或删除策略: " + policy);
        }
        throw new IllegalArgumentException("不支持的 MinIO 桶权限策略: " + policy);
    }

    /**
     * 创建底层 MinIO 客户端实例，供测试覆写注入桩对象。
     *
     * @return 新建的 MinIO 客户端
     */
    MinioClient createMinioClient() {
        return MinioClient.builder()
                .endpoint(ossSetting.getM_endpoint())
                .credentials(ossSetting.getM_accessKey(), ossSetting.getM_secretKey())
                .build();
    }

    /**
     * 获取并懒初始化 MinIO 客户端；目标桶不存在时自动创建并配置公开只读策略。
     *
     * @return 已初始化的 MinIO 客户端
     */
    private MinioClient getOssClient() {
        MinioClient existing = this.minioClient;
        if (existing != null) {
            return existing;
        }
        synchronized (this) {
            if (this.minioClient == null) {
                MinioClient client = createMinioClient();
                try {
                    String bucketName = ossSetting.getM_bucketName();
                    if (!client.bucketExists(BucketExistsArgs.builder().bucket(bucketName).build())) {
                        MakeBucketArgs makeBucketArgs = MakeBucketArgs.builder().bucket(bucketName).build();
                        client.makeBucket(makeBucketArgs);
                        setBucketPolicy(client, bucketName, "read-only");
                        log.info("创建 minio 桶成功（read-only）：{}", bucketName);
                    }
                    this.minioClient = client;
                } catch (Exception e) {
                    this.minioClient = null;
                    log.error("创建[{}]bucket失败", ossSetting.getM_bucketName(), e);
                    throw new ServiceException(ResultCode.OSS_DELETE_ERROR, e.getMessage());
                }
            }
        }
        return this.minioClient;
    }
}
