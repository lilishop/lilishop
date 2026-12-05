package cn.lili.modules.sms.plugin;

import cn.lili.modules.sms.entity.enums.SmsEnum;
import java.util.Map;

/**
 * 短信发送插件。签名和模板在短信服务商控制台维护。
 *
 * @author Bulbasaur
 * @since 2023-02-16
 */
public interface SmsPlugin extends AutoCloseable {
    /** 返回内置短信服务商枚举（第三方 SPI 插件无对应枚举时可返回 {@code null} 并覆写 {@link #pluginType()}）。 */
    SmsEnum pluginName();

    /**
     * 返回短信插件唯一策略标识（例如 ALI、TENCENT、HUAWEI、TWILIO）。
     *
     * @return 插件策略标识
     */
    default String pluginType() {
        SmsEnum smsEnum = pluginName();
        return smsEnum != null ? smsEnum.name() : null;
    }

    /** 使用已配置的签名和模板发送验证码或业务通知。 */
    void sendSmsCode(String signName, String mobile, Map<String, String> param, String templateCode);

    /**
     * 释放短信客户端连接资源（配置变更淘汰旧实例或容器停机时调用）。
     */
    @Override
    default void close() {
    }
}
