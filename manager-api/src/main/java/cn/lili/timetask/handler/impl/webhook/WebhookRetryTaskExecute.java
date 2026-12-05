package cn.lili.timetask.handler.impl.webhook;

import cn.lili.modules.webhook.service.WebhookDispatcherService;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

/**
 * Outbound Webhook 失败投递指数退避定时重试执行器。
 * 注册到 {@code li_timed_task} 由 {@code DynamicTaskManager}（Redisson 分布式锁保护）按分钟调度执行。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Slf4j
@Component("webhookRetryTaskExecute")
@RequiredArgsConstructor
public class WebhookRetryTaskExecute {

    /** Outbound Webhook 分发与重试服务 */
    private final WebhookDispatcherService webhookDispatcherService;

    /**
     * 扫描并重试已到达下次退避时间的 Webhook 投递记录。
     */
    public void execute() {
        int count = webhookDispatcherService.retryDueDeliveries();
        if (count > 0) {
            log.info("Outbound Webhook 定时退避重试本轮处理 {} 条投递记录", count);
        }
    }
}
