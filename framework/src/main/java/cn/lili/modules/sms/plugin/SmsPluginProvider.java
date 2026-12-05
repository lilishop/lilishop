package cn.lili.modules.sms.plugin;

import cn.lili.modules.system.entity.dto.SmsSetting;

/**
 * 短信发送插件 SPI 提供者接口。
 * <p>
 * 外部模块实现本接口并注册为 Spring Bean 即可零入侵接入新的短信服务商（如 Twilio、AWS SNS、云片等），
 * 无需修改 {@code SmsEnum} 或 {@link SmsPluginFactory} 核心代码。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public interface SmsPluginProvider {

    /**
     * 返回当前提供者支持的短信类型标识（不区分大小写，如 {@code ALI}、{@code TENCENT}、{@code TWILIO}）。
     *
     * @return 短信插件类型标识
     */
    String type();

    /**
     * 根据短信配置创建 {@link SmsPlugin} 实例。
     *
     * @param setting 短信系统设置
     * @return 短信发送插件实例
     */
    SmsPlugin create(SmsSetting setting);
}
