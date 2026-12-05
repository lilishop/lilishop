package cn.lili.modules.webhook.entity.vo;

import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Builder;
import lombok.Data;

import java.util.Date;

/**
 * Webhook 订阅端点管理端视图对象（签名密钥脱敏展示）。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
@Builder
public class WebhookEndpointVO {

    @Schema(description = "端点 ID")
    private String id;

    @Schema(description = "订阅端名称")
    private String name;

    @Schema(description = "回调 URL")
    private String url;

    @Schema(description = "脱敏后的签名密钥（仅展示末 4 位）")
    private String maskedSecret;

    @Schema(description = "订阅事件编码列表（逗号分隔或 *）")
    private String subscribedEvents;

    @Schema(description = "是否启用")
    private Boolean enabled;

    @Schema(description = "单次超时时间，单位毫秒")
    private Integer timeoutMs;

    @Schema(description = "失败最大重试次数")
    private Integer maxRetries;

    @Schema(description = "备注说明")
    private String remark;

    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @Schema(description = "创建时间")
    private Date createTime;
}
