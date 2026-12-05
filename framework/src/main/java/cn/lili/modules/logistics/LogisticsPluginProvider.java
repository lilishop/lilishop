package cn.lili.modules.logistics;

import cn.lili.modules.system.entity.dto.LogisticsSetting;

/**
 * 物流服务插件 SPI 提供者接口。
 * <p>
 * 外部模块实现本接口并注册为 Spring Bean 即可零入侵接入新的物流查询/电子面单服务商（如顺丰直连、菜鸟、DHL 等），
 * 无需修改 {@code LogisticsEnum} 或 {@link LogisticsPluginFactory} 核心代码。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public interface LogisticsPluginProvider {

    /**
     * 返回当前提供者支持的物流服务类型标识（不区分大小写，如 {@code KDNIAO}、{@code KUAIDI100}、{@code SF_DIRECT}）。
     *
     * @return 物流插件类型标识
     */
    String type();

    /**
     * 根据物流系统设置创建 {@link LogisticsPlugin} 实例。
     *
     * @param setting 物流系统设置
     * @return 物流插件实例
     */
    LogisticsPlugin create(LogisticsSetting setting);
}
