package cn.lili.modules.logistics;

import cn.lili.modules.logistics.entity.enums.LogisticsEnum;
import cn.lili.modules.logistics.plugin.kdniao.KdniaoPlugin;
import cn.lili.modules.logistics.plugin.kuaidi100.Kuaidi100Plugin;
import cn.lili.modules.system.entity.dto.LogisticsSetting;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.util.List;
import java.util.function.Function;

/**
 * 内置物流插件 SPI 提供者装配配置。
 * 将快递鸟、快递 100 统一注册为 {@link LogisticsPluginProvider} Bean 供 {@link LogisticsPluginFactory} 自动发现。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Configuration
public class BuiltInLogisticsPluginProviders {

    /**
     * 注册快递鸟物流插件提供者。
     *
     * @return KDNIAO 提供者
     */
    @Bean
    public LogisticsPluginProvider kdniaoLogisticsPluginProvider() {
        return provider(LogisticsEnum.KDNIAO.name(), KdniaoPlugin::new);
    }

    /**
     * 注册快递 100 物流插件提供者。
     *
     * @return KUAIDI100 提供者
     */
    @Bean
    public LogisticsPluginProvider kuaidi100LogisticsPluginProvider() {
        return provider(LogisticsEnum.KUAIDI100.name(), Kuaidi100Plugin::new);
    }

    /**
     * 返回全部内置物流插件提供者列表，供无 Spring 容器的单元测试使用。
     *
     * @return 内置提供者列表
     */
    public static List<LogisticsPluginProvider> defaults() {
        BuiltInLogisticsPluginProviders config = new BuiltInLogisticsPluginProviders();
        return List.of(
                config.kdniaoLogisticsPluginProvider(),
                config.kuaidi100LogisticsPluginProvider()
        );
    }

    /**
     * 按类型编码与构造器快速构建提供者实例。
     *
     * @param type    物流类型编码
     * @param creator 实例构造函数
     * @return 物流插件提供者
     */
    private static LogisticsPluginProvider provider(String type, Function<LogisticsSetting, LogisticsPlugin> creator) {
        return new LogisticsPluginProvider() {
            @Override
            public String type() {
                return type;
            }

            @Override
            public LogisticsPlugin create(LogisticsSetting setting) {
                return creator.apply(setting);
            }
        };
    }
}
