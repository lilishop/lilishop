package cn.lili.common.properties;

import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

/**
 * 异步消息队列主题配置属性
 * <p>
 * 绑定配置前缀 {@code lili.data.message}，配合基于 Redis 的 {@code LiliMessageTemplate}
 * 集中管理系统中各核心业务模块（促销、订单、商品、会员、通知、店铺、售后、库存流水等）的消息主题（Topic）。
 * </p>
 *
 * @author paulG
 * @since 2020/10/30
 **/
@Component
@Data
@NoArgsConstructor
@AllArgsConstructor
@Builder
@ConfigurationProperties(prefix = "lili.data.message")
public class MessageTopicProperties {

    /**
     * 促销活动相关主题（如秒杀、拼团、优惠券等定时/延时任务与状态变更）
     */
    private String promotionTopic;

    /**
     * 订单交易相关主题（如创建订单、支付完成、状态流转、核销发货等）
     */
    private String orderTopic;

    /**
     * 商品变动相关主题（如商品增删改、上下架、类目/参数变动等）
     */
    private String goodsTopic;

    /**
     * 会员用户相关主题（如注册、登录、签到、提现申请、评价等）
     */
    private String memberTopic;

    /**
     * 站内通知、公告与消息外发相关主题（按 Tag 区分站内信外发与通用节点通知）
     */
    private String noticeTopic;

    /**
     * 店铺/商家相关主题（如店铺入驻审核、店铺设置变更等）
     */
    private String storeTopic;

    /**
     * 售后退款退货相关主题（如售后单创建、审核、退款状态变更等）
     */
    private String afterSaleTopic;

    /**
     * 库存流水相关主题（如出库、入库、盘点调库流水）
     */
    @Builder.Default
    private String stockFlowTopic = "lili_stock_flow_topic";
}
