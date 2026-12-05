package cn.lili.timetask.dynamic;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

/**
 * 动态定时任务多副本协同与调度开关配置属性。
 * <p>
 * 支持通过 {@code lili.timetask.enabled=false} 在纯 Web 节点关闭本地调度（仍保留管理接口、手动触发与变更广播），
 * 并配置分布式互斥锁、防时钟漂移冷却窗及跨节点 Pub/Sub 广播通道参数。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
@Component
@ConfigurationProperties(prefix = "lili.timetask")
public class DynamicTaskProperties {

    @Schema(description = "是否在当前节点启用动态定时任务本地调度，默认 true；多副本做 Web/Worker 隔离时可在 Web 节点设为 false")
    private boolean enabled = true;

    @Schema(description = "定时调度防多节点时钟漂移最小冷却时长，单位秒，默认 3；小于等于 0 时关闭冷却窗，手动触发不受此限制")
    private long cooldownSeconds = 3L;

    @Schema(description = "定时任务分布式执行互斥锁 Redis Key 前缀")
    private String lockKeyPrefix = "lili:timetask:lock:";

    @Schema(description = "定时任务防时钟漂移冷却窗 Redis Key 前缀")
    private String cooldownKeyPrefix = "lili:timetask:cooldown:";

    @Schema(description = "跨节点广播动态任务变更的 Redisson Pub/Sub Topic 名称")
    private String syncTopic = "lili:timetask:sync";
}
