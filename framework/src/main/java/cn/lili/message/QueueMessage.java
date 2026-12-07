package cn.lili.message;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.util.UUID;

/**
 * Redis 队列消息体，替代 RocketMQ MessageExt。
 * 每条消息自带唯一 messageId，避免内容相同的延时消息在 Redis ZSet 中被去重覆盖；
 * 附加可选死信元数据字段（向后兼容旧版 JSON），用于排查消费失败原因与统计重放次数。
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class QueueMessage {

    @Schema(description = "消息唯一标识（UUID，防止内容相同的延时消息在 ZSet 中被覆盖）")
    private String messageId = UUID.randomUUID().toString();

    @Schema(description = "消息主题（对应 Redis Stream 业务主题名）")
    private String topic;

    @Schema(description = "消息标签（对应具体业务事件类型）")
    private String tag;

    @Schema(description = "UTF-8 编码的消息体字节数组")
    private byte[] body;

    @Schema(description = "消费重试次数计数，从 0 开始递增")
    private Integer retryCount = 0;

    @Schema(description = "最近一次消费失败的异常摘要（截断至 500 字符），未失败时为空")
    private String lastError;

    @Schema(description = "进入死信队列的时间戳（Unix 毫秒），未进入死信时为空")
    private Long failedAt;

    @Schema(description = "运维人工重放次数，默认 0")
    private Integer replayCount = 0;

    /**
     * 构造队列消息并自动生成唯一 messageId。
     *
     * @param topic 消息主题
     * @param tag   消息标签
     * @param body  UTF-8 编码的消息体字节数组
     */
    public QueueMessage(String topic, String tag, byte[] body) {
        this.messageId = UUID.randomUUID().toString();
        this.topic = topic;
        this.tag = tag;
        this.body = body;
        this.retryCount = 0;
        this.replayCount = 0;
    }

    /**
     * 兼容原 MessageExt.getTags() 命名，返回当前消息标签。
     *
     * @return 消息标签
     */
    public String getTags() {
        return tag;
    }
}
