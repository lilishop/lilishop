package cn.lili.modules.webhook.entity.enums;

/**
 * Outbound Webhook 投递记录生命周期状态枚举。
 * <p>
 * 状态流转：{@code PENDING}（待首次投递）→ {@code SUCCESS}（2xx 成功）或 {@code RETRYING}（退避等待重试）→
 * 达到最大重试次数后进入 {@code DEAD}（死信态，停止自动重试，可由管理端手动重放）。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public enum WebhookDeliveryStatus {

    /** 待投递 */
    PENDING,
    /** 投递成功（目标返回 2xx） */
    SUCCESS,
    /** 投递失败，等待指数退避重试 */
    RETRYING,
    /** 重试耗尽进入死信，支持管理端手动重放 */
    DEAD
}
