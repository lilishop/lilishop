package cn.lili.modules.webhook.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.webhook.entity.dos.WebhookDelivery;
import cn.lili.modules.webhook.entity.dos.WebhookEndpoint;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Map;

/**
 * Outbound Webhook 事件分发、退避重试与死信重放服务接口。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public interface WebhookDispatcherService {

    /**
     * 异步向全部已订阅指定事件的启用端点派发 Webhook 通知（永不向业务主链路抛出异常）。
     *
     * @param eventType   标准事件编码（如 order.paid）
     * @param businessKey 关联业务单号（如订单号、售后单号）
     * @param data        业务载荷键值表
     */
    void publish(String eventType, String businessKey, Map<String, Object> data);

    /**
     * 对单个投递记录执行一次签名校验、防 SSRF 复核与 HTTP 投递，并按结果推进状态至 SUCCESS/RETRYING/DEAD。
     *
     * @param delivery 投递记录
     * @param endpoint 目标订阅端点
     */
    void deliver(WebhookDelivery delivery, WebhookEndpoint endpoint);

    /**
     * 扫描并重试已到期（{@code status=RETRYING && nextRetryTime<=now}）的投递记录。
     *
     * @return 本次实际处理的重试条数
     */
    int retryDueDeliveries();

    /**
     * 向指定端点同步发送一次 {@code webhook.ping} 连通性测试事件。
     *
     * @param endpointId 端点 ID
     * @return 本次测试投递记录
     */
    WebhookDelivery sendTestPing(String endpointId);

    /**
     * 手动重放一条历史失败或死信投递记录（使用端点最新 URL 与密钥重新签名发送）。
     *
     * @param deliveryId 投递记录 ID
     * @return 重放后的投递记录
     */
    WebhookDelivery replay(String deliveryId);

    /**
     * 分页查询投递日志（支持按端点、事件编码、状态与业务单号过滤）。
     *
     * @param endpointId  端点 ID（可选）
     * @param eventType   事件编码（可选）
     * @param status      投递状态（可选）
     * @param businessKey 业务单号（可选）
     * @param pageVO      分页参数
     * @return 投递记录分页结果
     */
    IPage<WebhookDelivery> queryDeliveries(String endpointId, String eventType, String status,
                                           String businessKey, PageVO pageVO);
}
