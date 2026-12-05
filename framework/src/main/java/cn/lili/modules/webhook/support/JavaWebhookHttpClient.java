package cn.lili.modules.webhook.support;

import org.springframework.stereotype.Component;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Map;

/**
 * 基于 JDK 21 {@link HttpClient} 的默认 Outbound Webhook HTTP 投递实现。
 * <p>
 * 强制禁用自动重定向（{@link HttpClient.Redirect#NEVER}），防止公网回调地址通过 302 跳转绕过 SSRF 校验访问内网或云元数据。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Component
public class JavaWebhookHttpClient implements WebhookHttpClient {

    /** 禁用自动跳转的共享 HTTP 客户端 */
    private final HttpClient httpClient;

    /**
     * 构造默认 Webhook HTTP 客户端。
     */
    public JavaWebhookHttpClient() {
        this.httpClient = HttpClient.newBuilder()
                .followRedirects(HttpClient.Redirect.NEVER)
                .connectTimeout(Duration.ofSeconds(5))
                .build();
    }

    @Override
    public WebhookHttpResponse post(URI uri, Map<String, String> headers, String payload, int timeoutMs)
            throws IOException, InterruptedException {
        int safeTimeout = Math.max(1000, Math.min(timeoutMs, 30000));
        HttpRequest.Builder builder = HttpRequest.newBuilder(uri)
                .timeout(Duration.ofMillis(safeTimeout))
                .header("Content-Type", "application/json; charset=UTF-8")
                .POST(HttpRequest.BodyPublishers.ofString(payload == null ? "" : payload, StandardCharsets.UTF_8));
        if (headers != null) {
            headers.forEach(builder::header);
        }
        HttpResponse<String> response = httpClient.send(
                builder.build(),
                HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8)
        );
        return new WebhookHttpResponse(response.statusCode(), response.body());
    }
}
