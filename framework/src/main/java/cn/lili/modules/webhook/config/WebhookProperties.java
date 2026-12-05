package cn.lili.modules.webhook.config;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Outbound Webhook 投递引擎全局配置属性。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
@Component
@ConfigurationProperties(prefix = "lili.webhook")
public class WebhookProperties {

    @Schema(description = "是否启用 Outbound Webhook 事件投递，默认 true")
    private boolean enabled = true;

    @Schema(description = "是否允许投递至内网/回环/私网地址；生产环境必须为 false 以防范 SSRF，仅本地联调可显式开启")
    private boolean allowPrivateAddresses = false;

    @Schema(description = "默认单次 HTTP 投递超时时间，单位毫秒")
    private int defaultTimeoutMs = 5000;

    @Schema(description = "失败指数退避重试间隔序列，单位秒（默认 10s、60s、300s，超出长度时沿用末项）")
    private List<Integer> retryBackoffSeconds = new ArrayList<>(Arrays.asList(10, 60, 300));

    @Schema(description = "单次定时重试任务最多扫描的待重试投递记录条数")
    private int retryBatchSize = 50;
}
