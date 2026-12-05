package cn.lili.modules.sms.plugin;

import cn.lili.modules.sms.entity.enums.SmsEnum;
import cn.lili.modules.sms.plugin.impl.AliSmsPlugin;
import cn.lili.modules.sms.plugin.impl.HuaweiSmsPlugin;
import cn.lili.modules.sms.plugin.impl.TencentSmsPlugin;
import cn.lili.modules.system.entity.dto.SmsSetting;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.util.List;
import java.util.function.Function;

/**
 * 内置短信插件 SPI 提供者装配配置。
 * 将阿里云、腾讯云、华为云短信统一注册为 {@link SmsPluginProvider} Bean 供 {@link SmsPluginFactory} 自动发现。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Configuration
public class BuiltInSmsPluginProviders {

    /**
     * 注册阿里云短信插件提供者。
     *
     * @return ALI 提供者
     */
    @Bean
    public SmsPluginProvider aliSmsPluginProvider() {
        return provider(SmsEnum.ALI.name(), AliSmsPlugin::new);
    }

    /**
     * 注册腾讯云短信插件提供者。
     *
     * @return TENCENT 提供者
     */
    @Bean
    public SmsPluginProvider tencentSmsPluginProvider() {
        return provider(SmsEnum.TENCENT.name(), TencentSmsPlugin::new);
    }

    /**
     * 注册华为云短信插件提供者。
     *
     * @return HUAWEI 提供者
     */
    @Bean
    public SmsPluginProvider huaweiSmsPluginProvider() {
        return provider(SmsEnum.HUAWEI.name(), HuaweiSmsPlugin::new);
    }

    /**
     * 返回全部内置短信插件提供者列表，供无 Spring 容器的单元测试使用。
     *
     * @return 内置提供者列表
     */
    public static List<SmsPluginProvider> defaults() {
        BuiltInSmsPluginProviders config = new BuiltInSmsPluginProviders();
        return List.of(
                config.aliSmsPluginProvider(),
                config.tencentSmsPluginProvider(),
                config.huaweiSmsPluginProvider()
        );
    }

    /**
     * 按类型编码与构造器快速构建提供者实例。
     *
     * @param type    短信类型编码
     * @param creator 实例构造函数
     * @return 短信插件提供者
     */
    private static SmsPluginProvider provider(String type, Function<SmsSetting, SmsPlugin> creator) {
        return new SmsPluginProvider() {
            @Override
            public String type() {
                return type;
            }

            @Override
            public SmsPlugin create(SmsSetting setting) {
                return creator.apply(setting);
            }
        };
    }
}
