package cn.lili.modules.webhook.entity.dos;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

import java.util.Date;

/**
 * Outbound Webhook 事件投递记录与重试快照实体，对应数据表 {@code li_webhook_delivery}。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
@EqualsAndHashCode(callSuper = true)
@TableName("li_webhook_delivery")
public class WebhookDelivery extends BaseEntity {

    private static final long serialVersionUID = 1L;

    @Schema(description = "关联 li_webhook_endpoint.id")
    private String endpointId;

    @Schema(description = "发起投递时的目标回调 URL 快照")
    private String endpointUrl;

    @Schema(description = "标准业务事件编码（如 order.paid、after_sale.refunded）")
    private String eventType;

    @Schema(description = "关联业务单号（如订单号、售后单号），便于追踪与排错")
    private String businessKey;

    @Schema(description = "JSON 格式的完整事件载荷快照，重放时复用该快照")
    private String payload;

    @Schema(description = "投递状态：PENDING 待投递、SUCCESS 成功、RETRYING 退避重试中、DEAD 死信")
    private String status;

    @Schema(description = "已尝试投递次数（含首次投递）")
    private Integer attemptCount;

    @Schema(description = "本条记录允许的最大重试次数快照")
    private Integer maxRetries;

    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @Schema(description = "下次计划重试时间（仅 RETRYING 状态有效）")
    private Date nextRetryTime;

    @Schema(description = "最近一次目标服务返回的 HTTP 状态码")
    private Integer lastHttpStatus;

    @Schema(description = "最近一次目标响应体摘要（最多截断保留 500 字符）")
    private String lastResponseBody;

    @Schema(description = "最近一次失败异常或拒绝原因摘要")
    private String lastError;

    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @Schema(description = "最终成功投递时间")
    private Date deliveredTime;
}
