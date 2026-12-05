package cn.lili.modules.webhook.entity.dos;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

/**
 * Outbound Webhook 订阅端点配置实体，对应数据表 {@code li_webhook_endpoint}。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
@EqualsAndHashCode(callSuper = true)
@TableName("li_webhook_endpoint")
public class WebhookEndpoint extends BaseEntity {

    private static final long serialVersionUID = 1L;

    @Schema(description = "订阅端名称，便于后台区分不同外部系统（如 ERP、WMS、CRM）")
    private String name;

    @Schema(description = "目标回调 URL，仅允许 http/https 且默认禁止内网与云元数据地址")
    private String url;

    @Schema(description = "HMAC-SHA256 签名密钥，对外查询接口必须脱敏返回")
    private String secret;

    @Schema(description = "订阅事件编码列表（逗号分隔，如 order.paid,order.shipped，支持 * 订阅全部事件）")
    private String subscribedEvents;

    @Schema(description = "是否启用投递（true 启用，false 停用）")
    private Boolean enabled;

    @Schema(description = "单次 HTTP 请求超时时间，单位毫秒（建议 1000-30000，默认 5000）")
    private Integer timeoutMs;

    @Schema(description = "投递失败后的最大自动重试次数（0-6，默认 3）")
    private Integer maxRetries;

    @Schema(description = "端点用途备注")
    private String remark;
}
