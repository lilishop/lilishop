package cn.lili.modules.file.plugin;

import cn.lili.modules.file.entity.enums.OssEnum;

import java.io.InputStream;
import java.util.List;

/**
 * 文件插件接口
 *
 * @author Chopper
 */
public interface FilePlugin extends AutoCloseable {


    /**
     * 插件名称（内置枚举类型；第三方 SPI 扩展插件若无对应枚举可返回 {@code null} 并覆写 {@link #pluginType()}）
     */
    OssEnum pluginName();

    /**
     * 插件策略唯一标识（例如 LOCAL、MINIO、ALI_OSS、AWS_S3）。
     *
     * @return 插件类型编码
     */
    default String pluginType() {
        OssEnum ossEnum = pluginName();
        return ossEnum != null ? ossEnum.name() : null;
    }

    /**
     * 文件路径上传
     *
     * @param filePath
     * @param key
     * @return
     */
    String pathUpload(String filePath, String key);

    /**
     * 文件流上传
     *
     * @param inputStream
     * @param key
     * @return
     */
    default String inputStreamUpload(InputStream inputStream, String key) {
        return inputStreamUpload(inputStream, key, "application/octet-stream");
    }

    /**
     * 文件流上传（携带内容类型）
     *
     * @param inputStream 文件流
     * @param key         文件key
     * @param contentType 文件类型
     * @return 文件访问地址
     */
    String inputStreamUpload(InputStream inputStream, String key, String contentType);


    /**
     * 删除文件
     *
     * @param key
     */
    void deleteFile(List<String> key);

    /**
     * 释放插件内部持有的连接池或客户端资源（配置变更淘汰旧实例或容器停机时由工厂调用）。
     */
    @Override
    default void close() {
    }

}
