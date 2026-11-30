package cn.lili.message;

import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.util.UUID;

/**
 * Redis 队列消息体，替代 RocketMQ MessageExt。
 * 每条消息自带唯一 messageId，避免内容相同的延时消息在 Redis ZSet 中被去重覆盖。
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class QueueMessage {

    /**
     * 消息唯一标识（防止内容相同的延时消息在 ZSet 中被覆盖）
     */
    private String messageId = UUID.randomUUID().toString();

    private String topic;

    private String tag;

    private byte[] body;

    /**
     * 消费重试次数计数
     */
    private Integer retryCount = 0;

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
