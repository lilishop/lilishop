package cn.lili.modules.file.plugin.impl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.file.entity.enums.OssEnum;
import cn.lili.modules.file.plugin.FilePlugin;
import cn.lili.modules.system.entity.dto.OssSetting;
import com.aliyun.oss.ClientException;
import com.aliyun.oss.OSS;
import com.aliyun.oss.OSSClientBuilder;
import com.aliyun.oss.OSSException;
import com.aliyun.oss.model.DeleteObjectsRequest;
import com.aliyun.oss.model.ObjectMetadata;
import lombok.extern.slf4j.Slf4j;

import java.io.File;
import java.io.InputStream;
import java.util.List;
import java.util.function.Supplier;

/**
 * 阿里 OSS 文件操作实现。
 * <p>
 * 复用线程安全的 {@link OSS} 客户端连接池（双重检查懒加载），避免每次上传/删除重复创建和销毁连接池；
 * 在配置变更淘汰旧插件实例或容器关闭时通过 {@link #close()} 统一释放底层资源。
 *
 * @author Chopper
 */
@Slf4j
public class AliFilePlugin implements FilePlugin {

    /** 对象存储配置 */
    private final OssSetting ossSetting;
    /** 阿里云 OSS 客户端构造器 */
    private final Supplier<OSS> clientSupplier;
    /** 可复用的阿里云 OSS 客户端实例 */
    private volatile OSS ossClient;

    /**
     * 使用当前对象存储配置构造阿里云 OSS 插件。
     *
     * @param ossSetting 对象存储配置
     */
    public AliFilePlugin(OssSetting ossSetting) {
        this(ossSetting, () -> new OSSClientBuilder().build(
                ossSetting.getAliyunOSSEndPoint(),
                ossSetting.getAliyunOSSAccessKeyId(),
                ossSetting.getAliyunOSSAccessKeySecret()));
    }

    /**
     * 允许测试注入自定义 OSS 客户端供应器的包级构造方法。
     *
     * @param ossSetting     对象存储配置
     * @param clientSupplier OSS 客户端供应器
     */
    AliFilePlugin(OssSetting ossSetting, Supplier<OSS> clientSupplier) {
        this.ossSetting = ossSetting;
        this.clientSupplier = clientSupplier;
    }

    @Override
    public OssEnum pluginName() {
        return OssEnum.ALI_OSS;
    }

    @Override
    public String pathUpload(String filePath, String key) {
        try {
            getOssClient().putObject(ossSetting.getAliyunOSSBucketName(), key, new File(filePath));
            return getUrlPrefix() + key;
        } catch (OSSException oe) {
            logOssException(oe);
            throw new ServiceException(ResultCode.OSS_EXCEPTION_ERROR);
        } catch (ClientException ce) {
            logClientException(ce);
            throw new ServiceException(ResultCode.OSS_EXCEPTION_ERROR);
        }
    }

    @Override
    public String inputStreamUpload(InputStream inputStream, String key, String contentType) {
        try {
            ObjectMetadata meta = new ObjectMetadata();
            meta.setContentType(contentType);
            getOssClient().putObject(ossSetting.getAliyunOSSBucketName(), key, inputStream, meta);
            return getUrlPrefix() + key;
        } catch (OSSException oe) {
            logOssException(oe);
            throw new ServiceException(ResultCode.OSS_EXCEPTION_ERROR);
        } catch (ClientException ce) {
            logClientException(ce);
            throw new ServiceException(ResultCode.OSS_EXCEPTION_ERROR);
        }
    }

    @Override
    public void deleteFile(List<String> key) {
        try {
            getOssClient().deleteObjects(
                    new DeleteObjectsRequest(ossSetting.getAliyunOSSBucketName()).withKeys(key));
        } catch (OSSException oe) {
            logOssException(oe);
            throw new ServiceException(ResultCode.OSS_DELETE_ERROR);
        } catch (ClientException ce) {
            logClientException(ce);
            throw new ServiceException(ResultCode.OSS_DELETE_ERROR);
        }
    }

    @Override
    public void close() {
        OSS client = this.ossClient;
        if (client == null) {
            return;
        }
        synchronized (this) {
            client = this.ossClient;
            this.ossClient = null;
        }
        if (client != null) {
            client.shutdown();
        }
    }

    /**
     * 双重检查懒加载线程安全的阿里云 OSS 客户端。
     *
     * @return OSS 客户端
     */
    private OSS getOssClient() {
        OSS client = this.ossClient;
        if (client == null) {
            synchronized (this) {
                client = this.ossClient;
                if (client == null) {
                    client = clientSupplier.get();
                    this.ossClient = client;
                }
            }
        }
        return client;
    }

    /**
     * 获取外网访问 URL 前缀。
     *
     * @return HTTPS 域名访问前缀
     */
    private String getUrlPrefix() {
        return "https://" + ossSetting.getAliyunOSSBucketName() + "." + ossSetting.getAliyunOSSEndPoint() + "/";
    }

    /**
     * 记录阿里云 OSS 服务端异常明细。
     *
     * @param oe 服务端异常
     */
    private void logOssException(OSSException oe) {
        log.error("阿里云 OSS 服务端异常: code={}, message={}, requestId={}, hostId={}",
                oe.getErrorCode(), oe.getErrorMessage(), oe.getRequestId(), oe.getHostId());
    }

    /**
     * 记录阿里云 OSS 客户端通信异常明细。
     *
     * @param ce 客户端异常
     */
    private void logClientException(ClientException ce) {
        log.error("阿里云 OSS 客户端通信异常: {}", ce.getMessage(), ce);
    }
}
