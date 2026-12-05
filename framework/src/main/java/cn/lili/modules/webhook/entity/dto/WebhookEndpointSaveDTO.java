package cn.lili.modules.webhook.entity.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.validation.constraints.Max;
import jakarta.validation.constraints.Min;
import jakarta.validation.constraints.NotBlank;
import jakarta.validation.constraints.Size;
import lombok.Data;

/**
 * 新增或修改 Webhook 订阅端点请求参数。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
public class WebhookEndpointSaveDTO {

    @NotBlank(message = "订阅端名称不能为空")
    @Size(max = 64, message = "订阅端名称长度不能超过 64")
    @Schema(description = "订阅端名称")
    private String name;

    @NotBlank(message = "回调 URL 不能为空")
    @Size(max = 512, message = "回调 URL 长度不能超过 512")
    @Schema(description = "目标回调 URL（仅支持 http/https 公网地址）")
    private String url;

    @Size(min = 16, max = 128, message = "签名密钥长度须在 16 到 128 之间")
    @Schema(description = "HMAC-SHA256 签名密钥；新增留空时服务端自动生成，修改留空时保持原密钥不变")
    private String secret;

    @NotBlank(message = "订阅事件不能为空")
    @Size(max = 512, message = "订阅事件长度不能超过 512")
    @Schema(description = "订阅事件编码（逗号分隔或 *）")
    private String subscribedEvents;

    @Schema(description = "是否启用，默认 true")
    private Boolean enabled = true;

    @Min(value = 1000, message = "超时时间不能小于 1000 毫秒")
    @Max(value = 30000, message = "超时时间不能大于 30000 毫秒")
    @Schema(description = "单次请求超时时间，单位毫秒（1000-30000，默认 5000）")
    private Integer timeoutMs = 5000;

    @Min(value = 0, message = "最大重试次数不能小于 0")
    @Max(value = 6, message = "最大重试次数不能大于 6")
    @Schema(description = "失败最大重试次数（0-6，默认 3）")
    private Integer maxRetries = 3;

    @Size(max = 255, message = "备注长度不能超过 255")
    @Schema(description = "备注说明")
    private String remark;
}
