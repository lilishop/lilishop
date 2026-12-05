package cn.lili.modules.system.entity.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;
import java.util.Map;

/**
 * 短信配置
 * 这里在前台不做调整，方便客户直接把服务商的内容配置在我们平台
 *
 * @author Chopper
 * @since 2020/11/30 15:23
 */
@Data
public class SmsSetting implements Serializable {

    /**
     * 类型
     */
    private String type;
    /**
     * 是否测试模式
     */
    private Boolean isTestModel;
    /**
     * 登录短信模板CODE
     */
    private String loginTemplateCode;
    /**
     * 注册短信模板CODE
     */
    private String registerTemplateCode;
    /**
     * 找回密码短信模板CODE
     */
    private String findPasswordTemplateCode;
    /**
     * 设置密码短信模板CODE
     */
    private String walletPasswordTemplateCode;
    /**
     * 支付密码短信模板CODE
     */
    private String payPasswordTemplateCode;

    /**
     * key
     */
    private String accessKeyId;
    /**
     * 密钥
     */
    private String accessSecret;
    /**
     * 签名
     */
    private String signName;


    /**
     * 腾讯云 用户的 SecretId
     */
    String tencentSecretId;
    /**
     * 腾讯云 用户的 SecretKey
     */
    String tencentSecretKey;
    /* 短信应用ID: 短信SdkAppId在 [短信控制台] 添加应用后生成的实际SdkAppId，示例如1400006666 */
    String tencentSdkAppId;
    /* 短信签名内容: 使用 UTF-8 编码，必须填写已审核通过的签名 */
    String tencentSignName;

    /**
     * 华为 APP_Key
     */
    String huaweiAppKey;
    /**
     * 华为 APP_Secret
     */
    String huaweiAppSecret;

    /**
     * 国内短信签名通道号或国际/港澳台短信通道号
     */
    String huaweiSender;
    /**
     * 签名名称
     */
    String huaweiSignature;

    @Schema(description = "扩展插件自定义配置键值对，供第三方 SPI 短信插件透传参数而无需修改核心配置类")
    private Map<String, Object> extra;
}
