package cn.lili.modules.webhook.serviceimpl;

import cn.lili.modules.webhook.config.WebhookProperties;
import cn.lili.modules.webhook.entity.dos.WebhookDelivery;
import cn.lili.modules.webhook.entity.dos.WebhookEndpoint;
import cn.lili.modules.webhook.entity.enums.WebhookDeliveryStatus;
import cn.lili.modules.webhook.entity.enums.WebhookEventType;
import cn.lili.modules.webhook.mapper.WebhookDeliveryMapper;
import cn.lili.modules.webhook.service.WebhookEndpointService;
import cn.lili.modules.webhook.support.WebhookHttpClient;
import cn.lili.modules.webhook.support.WebhookSigner;
import cn.lili.modules.webhook.support.WebhookUrlValidator;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.net.URI;
import java.time.Clock;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * Outbound Webhook 分发、签名请求头、指数退避重试、死信流转与人工重放单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class WebhookDispatcherServiceImplTest {

    private static final Instant FIXED_NOW = Instant.parse("2026-12-05T12:00:00Z");

    private WebhookEndpointService endpointService;
    private WebhookDeliveryMapper deliveryMapper;
    private WebhookUrlValidator urlValidator;
    private WebhookHttpClient httpClient;
    private WebhookProperties properties;
    private WebhookDispatcherServiceImpl dispatcher;

    /**
     * 初始化固定时钟与同步执行器，确保投递状态与退避时间精确可断言。
     */
    @BeforeEach
    void setUp() {
        endpointService = mock(WebhookEndpointService.class);
        deliveryMapper = mock(WebhookDeliveryMapper.class);
        urlValidator = mock(WebhookUrlValidator.class);
        httpClient = mock(WebhookHttpClient.class);
        properties = new WebhookProperties();
        dispatcher = WebhookDispatcherServiceImpl.forTest(
                endpointService,
                deliveryMapper,
                urlValidator,
                httpClient,
                properties,
                Runnable::run,
                Clock.fixed(FIXED_NOW, ZoneOffset.UTC)
        );
    }

    /**
     * 验证事件发布成功时携带标准请求头及可验签 HMAC-SHA256 签名，并推进状态为 SUCCESS。
     */
    @Test
    @SuppressWarnings("unchecked")
    void publishShouldDeliverSignedPayloadAndMarkSuccessOn2xx() throws Exception {
        WebhookEndpoint endpoint = buildEndpoint("ep-1", "https://erp.example.com/hook", "whsec_test_secret_123456", 3);
        when(endpointService.listEnabledForEvent(WebhookEventType.ORDER_PAID.getCode())).thenReturn(List.of(endpoint));
        when(urlValidator.validate(endpoint.getUrl())).thenReturn(URI.create(endpoint.getUrl()));
        when(httpClient.post(any(), any(), anyString(), anyInt()))
                .thenReturn(new WebhookHttpClient.WebhookHttpResponse(200, "ok"));
        doAnswer(inv -> {
            WebhookDelivery d = inv.getArgument(0);
            d.setId("del-100");
            return 1;
        }).when(deliveryMapper).insert(any(WebhookDelivery.class));

        dispatcher.publish(WebhookEventType.ORDER_PAID.getCode(), "O20261205001", Map.of("orderSn", "O20261205001"));

        ArgumentCaptor<Map<String, String>> headersCaptor = ArgumentCaptor.forClass(Map.class);
        ArgumentCaptor<String> payloadCaptor = ArgumentCaptor.forClass(String.class);
        verify(httpClient).post(eq(URI.create(endpoint.getUrl())), headersCaptor.capture(), payloadCaptor.capture(), eq(5000));

        Map<String, String> headers = headersCaptor.getValue();
        assertEquals("order.paid", headers.get(WebhookSigner.HEADER_EVENT));
        assertEquals("del-100", headers.get(WebhookSigner.HEADER_DELIVERY_ID));
        assertEquals(String.valueOf(FIXED_NOW.getEpochSecond()), headers.get(WebhookSigner.HEADER_TIMESTAMP));
        assertTrue(WebhookSigner.verify(
                endpoint.getSecret(),
                headers.get(WebhookSigner.HEADER_TIMESTAMP),
                payloadCaptor.getValue(),
                headers.get(WebhookSigner.HEADER_SIGNATURE)
        ));

        ArgumentCaptor<WebhookDelivery> updateCaptor = ArgumentCaptor.forClass(WebhookDelivery.class);
        verify(deliveryMapper).updateById(updateCaptor.capture());
        assertEquals(WebhookDeliveryStatus.SUCCESS.name(), updateCaptor.getValue().getStatus());
        assertEquals(200, updateCaptor.getValue().getLastHttpStatus());
        assertNotNull(updateCaptor.getValue().getDeliveredTime());
    }

    /**
     * 验证连续失败时按 10s / 60s / 300s 指数退避重试，超出 maxRetries 进入 DEAD，并支持手动 replay 恢复成功。
     */
    @Test
    void deliverShouldBackoffThenEnterDeadLetterAndSupportReplay() throws Exception {
        WebhookEndpoint endpoint = buildEndpoint("ep-2", "https://wms.example.com/hook", "whsec_wms_secret_123456", 3);
        when(urlValidator.validate(endpoint.getUrl())).thenReturn(URI.create(endpoint.getUrl()));
        when(httpClient.post(any(), any(), anyString(), anyInt()))
                .thenReturn(new WebhookHttpClient.WebhookHttpResponse(500, "internal error"));

        WebhookDelivery delivery = new WebhookDelivery();
        delivery.setId("del-200");
        delivery.setEndpointId(endpoint.getId());
        delivery.setEventType(WebhookEventType.ORDER_SHIPPED.getCode());
        delivery.setPayload("{\"eventType\":\"order.shipped\"}");
        delivery.setAttemptCount(0);
        delivery.setMaxRetries(3);

        // 第 1 次失败 -> 退避 10s
        dispatcher.deliver(delivery, endpoint);
        assertEquals(WebhookDeliveryStatus.RETRYING.name(), delivery.getStatus());
        assertEquals(FIXED_NOW.plusSeconds(10), delivery.getNextRetryTime().toInstant());

        // 第 2 次失败 -> 退避 60s
        dispatcher.deliver(delivery, endpoint);
        assertEquals(WebhookDeliveryStatus.RETRYING.name(), delivery.getStatus());
        assertEquals(FIXED_NOW.plusSeconds(60), delivery.getNextRetryTime().toInstant());

        // 第 3 次失败 -> 退避 300s
        dispatcher.deliver(delivery, endpoint);
        assertEquals(WebhookDeliveryStatus.RETRYING.name(), delivery.getStatus());
        assertEquals(FIXED_NOW.plusSeconds(300), delivery.getNextRetryTime().toInstant());

        // 第 4 次失败（超过 maxRetries=3） -> 死信 DEAD
        dispatcher.deliver(delivery, endpoint);
        assertEquals(WebhookDeliveryStatus.DEAD.name(), delivery.getStatus());
        assertNull(delivery.getNextRetryTime());

        // 人工重放且目标恢复 200 -> SUCCESS
        when(deliveryMapper.selectById("del-200")).thenReturn(delivery);
        when(endpointService.getById(endpoint.getId())).thenReturn(endpoint);
        when(httpClient.post(any(), any(), anyString(), anyInt()))
                .thenReturn(new WebhookHttpClient.WebhookHttpResponse(200, "replayed"));

        WebhookDelivery replayed = dispatcher.replay("del-200");
        assertEquals(WebhookDeliveryStatus.SUCCESS.name(), replayed.getStatus());
        assertEquals(1, replayed.getAttemptCount());
        assertEquals(200, replayed.getLastHttpStatus());
    }

    /**
     * 验证投递前若触发防 SSRF 校验拒绝，绝不发起实际 HTTP 请求，并将投递安全标记为失败。
     */
    @Test
    void deliverShouldNeverSendHttpRequestWhenSsrfValidationFails() throws Exception {
        WebhookEndpoint endpoint = buildEndpoint("ep-3", "http://169.254.169.254/latest/meta-data", "whsec_secret_123456", 0);
        when(urlValidator.validate(endpoint.getUrl())).thenThrow(new IllegalArgumentException("SSRF blocked"));

        WebhookDelivery delivery = new WebhookDelivery();
        delivery.setId("del-ssrf");
        delivery.setEndpointId(endpoint.getId());
        delivery.setEventType(WebhookEventType.ORDER_CREATED.getCode());
        delivery.setPayload("{}");
        delivery.setAttemptCount(0);
        delivery.setMaxRetries(0);

        dispatcher.deliver(delivery, endpoint);

        verifyNoInteractions(httpClient);
        assertEquals(WebhookDeliveryStatus.DEAD.name(), delivery.getStatus());
        assertTrue(delivery.getLastError().contains("SSRF blocked"));
    }

    /**
     * 构造测试用 Webhook 端点。
     *
     * @param id         端点 ID
     * @param url        目标地址
     * @param secret     签名密钥
     * @param maxRetries 最大重试次数
     * @return 端点实体
     */
    private WebhookEndpoint buildEndpoint(String id, String url, String secret, int maxRetries) {
        WebhookEndpoint endpoint = new WebhookEndpoint();
        endpoint.setId(id);
        endpoint.setName("测试端点");
        endpoint.setUrl(url);
        endpoint.setSecret(secret);
        endpoint.setSubscribedEvents("*");
        endpoint.setEnabled(true);
        endpoint.setTimeoutMs(5000);
        endpoint.setMaxRetries(maxRetries);
        return endpoint;
    }
}
