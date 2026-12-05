package cn.lili.modules.webhook.support;

import java.io.IOException;
import java.net.URI;
import java.util.Map;

/**
 * Outbound Webhook HTTP 投递客户端抽象接口（便于单测隔离网络及后续替换底层传输实现）。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public interface WebhookHttpClient {

    /**
     * 发送 Webhook POST 请求并返回状态码与响应体。
     *
     * @param uri       目标 URI（需已通过 SSRF 校验）
     * @param headers   请求头集合（含签名、事件名、投递 ID、时间戳）
     * @param payload   JSON 请求体
     * @param timeoutMs 请求超时时间，单位毫秒
     * @return HTTP 响应摘要
     * @throws IOException          网络或 I/O 异常
     * @throws InterruptedException 线程中断异常
     */
    WebhookHttpResponse post(URI uri, Map<String, String> headers, String payload, int timeoutMs)
            throws IOException, InterruptedException;

    /**
     * Webhook HTTP 响应摘要记录。
     *
     * @param statusCode HTTP 状态码
     * @param body       响应体文本
     * @author Bulbasaur
     * @since 2026-12-05
     */
    record WebhookHttpResponse(int statusCode, String body) {

        /**
         * 判断响应码是否属于 2xx 投递成功范围。
         *
         * @return {@code true} 表示成功
         */
        public boolean is2xxSuccessful() {
            return statusCode >= 200 && statusCode < 300;
        }
    }
}
