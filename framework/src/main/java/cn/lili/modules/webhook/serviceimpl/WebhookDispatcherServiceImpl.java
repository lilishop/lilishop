package cn.lili.modules.webhook.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.ThreadPoolUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.webhook.config.WebhookProperties;
import cn.lili.modules.webhook.entity.dos.WebhookDelivery;
import cn.lili.modules.webhook.entity.dos.WebhookEndpoint;
import cn.lili.modules.webhook.entity.enums.WebhookDeliveryStatus;
import cn.lili.modules.webhook.entity.enums.WebhookEventType;
import cn.lili.modules.webhook.mapper.WebhookDeliveryMapper;
import cn.lili.modules.webhook.service.WebhookDispatcherService;
import cn.lili.modules.webhook.service.WebhookEndpointService;
import cn.lili.modules.webhook.support.WebhookHttpClient;
import cn.lili.modules.webhook.support.WebhookSigner;
import cn.lili.modules.webhook.support.WebhookUrlValidator;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.net.URI;
import java.time.Clock;
import java.time.Instant;
import java.util.Date;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.Executor;

/**
 * Outbound Webhook 事件分发、HMAC-SHA256 签名投递、指数退避重试与死信重放实现。
 * <p>
 * 关键规则与边界：
 * <ul>
 *   <li>事件发布采用异步线程池执行并吞掉非关键异常，确保外部回调故障绝不阻断下单、支付、发货、售后主事务；</li>
 *   <li>每次投递前均重新执行 {@link WebhookUrlValidator#validate(String)}，配合禁用 302 跳转的 HTTP 客户端防范 DNS Rebinding 与 SSRF；</li>
 *   <li>失败后按 {@code retryBackoffSeconds}（默认 10s / 60s / 300s）执行指数退避，超过 {@code maxRetries} 进入 {@code DEAD} 死信态，支持管理端手动重放。</li>
 * </ul>
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Slf4j
@Service
public class WebhookDispatcherServiceImpl implements WebhookDispatcherService {

    /** 响应体与错误摘要最大落库长度 */
    private static final int MAX_SUMMARY_LENGTH = 500;

    /** Webhook 订阅端点服务 */
    private final WebhookEndpointService endpointService;
    /** Webhook 投递记录数据访问 */
    private final WebhookDeliveryMapper deliveryMapper;
    /** 回调地址防 SSRF 校验器 */
    private final WebhookUrlValidator urlValidator;
    /** HTTP 投递客户端 */
    private final WebhookHttpClient httpClient;
    /** Webhook 全局配置 */
    private final WebhookProperties properties;
    /** 异步投递执行器 */
    private Executor executor = ThreadPoolUtil.getPool();
    /** 时钟源（便于测试验证时间戳签名与重试退避时间） */
    private Clock clock = Clock.systemUTC();

    /**
     * Spring 容器默认构造方法（使用公共线程池与系统 UTC 时钟，保持单构造器零 @Autowired 注入）。
     *
     * @param endpointService 订阅端点服务
     * @param deliveryMapper  投递记录 Mapper
     * @param urlValidator    防 SSRF 校验器
     * @param httpClient      HTTP 投递客户端
     * @param properties      全局配置
     */
    public WebhookDispatcherServiceImpl(WebhookEndpointService endpointService,
                                        WebhookDeliveryMapper deliveryMapper,
                                        WebhookUrlValidator urlValidator,
                                        WebhookHttpClient httpClient,
                                        WebhookProperties properties) {
        this.endpointService = endpointService;
        this.deliveryMapper = deliveryMapper;
        this.urlValidator = urlValidator;
        this.httpClient = httpClient;
        this.properties = properties != null ? properties : new WebhookProperties();
    }

    /**
     * 构造注入同步执行器与固定时钟的分发器实例，供单元测试使用。
     *
     * @param endpointService 订阅端点服务
     * @param deliveryMapper  投递记录 Mapper
     * @param urlValidator    防 SSRF 校验器
     * @param httpClient      HTTP 投递客户端
     * @param properties      全局配置
     * @param executor        异步执行器
     * @param clock           时钟源
     * @return 分发器实例
     */
    static WebhookDispatcherServiceImpl forTest(WebhookEndpointService endpointService,
                                                WebhookDeliveryMapper deliveryMapper,
                                                WebhookUrlValidator urlValidator,
                                                WebhookHttpClient httpClient,
                                                WebhookProperties properties,
                                                Executor executor,
                                                Clock clock) {
        WebhookDispatcherServiceImpl service = new WebhookDispatcherServiceImpl(
                endpointService, deliveryMapper, urlValidator, httpClient, properties);
        service.executor = executor;
        service.clock = clock;
        return service;
    }

    @Override
    public void publish(String eventType, String businessKey, Map<String, Object> data) {
        if (!properties.isEnabled() || CharSequenceUtil.isBlank(eventType)) {
            return;
        }
        try {
            List<WebhookEndpoint> endpoints = endpointService.listEnabledForEvent(eventType);
            if (endpoints == null || endpoints.isEmpty()) {
                return;
            }
            String envelope = buildPayloadEnvelope(eventType, businessKey, data);
            for (WebhookEndpoint endpoint : endpoints) {
                WebhookDelivery delivery = buildPendingDelivery(endpoint, eventType, businessKey, envelope);
                deliveryMapper.insert(delivery);
                executor.execute(() -> deliver(delivery, endpoint));
            }
        } catch (Exception e) {
            log.error("发布 Outbound Webhook 事件异常（已隔离不影响主业务）: eventType={}, businessKey={}",
                    eventType, businessKey, e);
        }
    }

    @Override
    public void deliver(WebhookDelivery delivery, WebhookEndpoint endpoint) {
        int nextAttempt = (delivery.getAttemptCount() == null ? 0 : delivery.getAttemptCount()) + 1;
        delivery.setAttemptCount(nextAttempt);
        delivery.setEndpointUrl(endpoint.getUrl());

        try {
            // 每次投递前重新执行防 SSRF 校验，抵御 DNS Rebinding
            URI uri = urlValidator.validate(endpoint.getUrl());
            String timestamp = String.valueOf(clock.instant().getEpochSecond());
            String deliveryId = CharSequenceUtil.isNotBlank(delivery.getId())
                    ? delivery.getId()
                    : UUID.randomUUID().toString();
            String signature = WebhookSigner.sign(endpoint.getSecret(), timestamp, delivery.getPayload());

            Map<String, String> headers = new LinkedHashMap<>();
            headers.put(WebhookSigner.HEADER_EVENT, delivery.getEventType());
            headers.put(WebhookSigner.HEADER_DELIVERY_ID, deliveryId);
            headers.put(WebhookSigner.HEADER_TIMESTAMP, timestamp);
            headers.put(WebhookSigner.HEADER_SIGNATURE, signature);

            int timeoutMs = endpoint.getTimeoutMs() != null
                    ? endpoint.getTimeoutMs()
                    : properties.getDefaultTimeoutMs();

            WebhookHttpClient.WebhookHttpResponse response = httpClient.post(
                    uri, headers, delivery.getPayload(), timeoutMs);
            delivery.setLastHttpStatus(response.statusCode());
            delivery.setLastResponseBody(truncate(response.body()));

            if (response.is2xxSuccessful()) {
                delivery.setStatus(WebhookDeliveryStatus.SUCCESS.name());
                delivery.setNextRetryTime(null);
                delivery.setLastError(null);
                delivery.setDeliveredTime(Date.from(clock.instant()));
                deliveryMapper.updateById(delivery);
                return;
            }

            markFailed(delivery, "目标服务返回非 2xx 状态码: HTTP " + response.statusCode());
        } catch (Exception e) {
            log.warn("Webhook 投递失败: deliveryId={}, endpointId={}, eventType={}, attempt={}, reason={}",
                    delivery.getId(), delivery.getEndpointId(), delivery.getEventType(), nextAttempt, e.getMessage());
            markFailed(delivery, e.getMessage() != null ? e.getMessage() : e.getClass().getSimpleName());
        }
    }

    @Override
    public int retryDueDeliveries() {
        if (!properties.isEnabled()) {
            return 0;
        }
        Date now = Date.from(clock.instant());
        int batchSize = Math.max(1, properties.getRetryBatchSize());
        List<WebhookDelivery> dueList = deliveryMapper.selectList(
                new LambdaQueryWrapper<WebhookDelivery>()
                        .eq(WebhookDelivery::getStatus, WebhookDeliveryStatus.RETRYING.name())
                        .le(WebhookDelivery::getNextRetryTime, now)
                        .orderByAsc(WebhookDelivery::getNextRetryTime)
                        .last("LIMIT " + batchSize)
        );
        if (dueList == null || dueList.isEmpty()) {
            return 0;
        }

        int processed = 0;
        for (WebhookDelivery delivery : dueList) {
            WebhookEndpoint endpoint = endpointService.getById(delivery.getEndpointId());
            if (endpoint == null || !Boolean.TRUE.equals(endpoint.getEnabled())) {
                delivery.setStatus(WebhookDeliveryStatus.DEAD.name());
                delivery.setNextRetryTime(null);
                delivery.setLastError("关联 Webhook 订阅端点已停用或删除，停止自动重试");
                deliveryMapper.updateById(delivery);
                processed++;
                continue;
            }
            deliver(delivery, endpoint);
            processed++;
        }
        return processed;
    }

    @Override
    public WebhookDelivery sendTestPing(String endpointId) {
        WebhookEndpoint endpoint = endpointService.getById(endpointId);
        if (endpoint == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 订阅端点不存在: " + endpointId);
        }
        Map<String, Object> pingData = new LinkedHashMap<>();
        pingData.put("endpointId", endpoint.getId());
        pingData.put("endpointName", endpoint.getName());
        pingData.put("message", "Lilishop webhook connectivity test");

        String envelope = buildPayloadEnvelope(WebhookEventType.TEST_PING.getCode(), endpoint.getId(), pingData);
        WebhookDelivery delivery = buildPendingDelivery(
                endpoint, WebhookEventType.TEST_PING.getCode(), endpoint.getId(), envelope);
        delivery.setMaxRetries(0);
        deliveryMapper.insert(delivery);
        deliver(delivery, endpoint);
        return delivery;
    }

    @Override
    public WebhookDelivery replay(String deliveryId) {
        WebhookDelivery delivery = deliveryMapper.selectById(deliveryId);
        if (delivery == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 投递记录不存在: " + deliveryId);
        }
        WebhookEndpoint endpoint = endpointService.getById(delivery.getEndpointId());
        if (endpoint == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "关联的 Webhook 订阅端点已删除，无法重放");
        }
        delivery.setAttemptCount(0);
        delivery.setStatus(WebhookDeliveryStatus.PENDING.name());
        delivery.setNextRetryTime(null);
        delivery.setLastError(null);
        delivery.setEndpointUrl(endpoint.getUrl());
        deliver(delivery, endpoint);
        return delivery;
    }

    @Override
    public IPage<WebhookDelivery> queryDeliveries(String endpointId, String eventType, String status,
                                                  String businessKey, PageVO pageVO) {
        LambdaQueryWrapper<WebhookDelivery> wrapper = new LambdaQueryWrapper<WebhookDelivery>()
                .eq(CharSequenceUtil.isNotBlank(endpointId), WebhookDelivery::getEndpointId, endpointId)
                .eq(CharSequenceUtil.isNotBlank(eventType), WebhookDelivery::getEventType, eventType)
                .eq(CharSequenceUtil.isNotBlank(status), WebhookDelivery::getStatus, status)
                .eq(CharSequenceUtil.isNotBlank(businessKey), WebhookDelivery::getBusinessKey, businessKey)
                .orderByDesc(WebhookDelivery::getCreateTime);
        return deliveryMapper.selectPage(PageUtil.initPage(pageVO), wrapper);
    }

    /**
     * 构造统一标准的 Webhook JSON 事件信封。
     *
     * @param eventType   事件编码
     * @param businessKey 业务单号
     * @param data        业务载荷
     * @return JSON 字符串
     */
    private String buildPayloadEnvelope(String eventType, String businessKey, Map<String, Object> data) {
        Map<String, Object> envelope = new LinkedHashMap<>();
        envelope.put("eventId", UUID.randomUUID().toString());
        envelope.put("eventType", eventType);
        envelope.put("timestamp", clock.instant().getEpochSecond());
        envelope.put("businessKey", businessKey);
        envelope.put("data", data != null ? data : Map.of());
        return JSONUtil.toJsonStr(envelope);
    }

    /**
     * 构造初始待投递记录实体。
     *
     * @param endpoint    目标端点
     * @param eventType   事件编码
     * @param businessKey 业务单号
     * @param payload     JSON 载荷
     * @return 待投递记录
     */
    private WebhookDelivery buildPendingDelivery(WebhookEndpoint endpoint, String eventType,
                                                 String businessKey, String payload) {
        WebhookDelivery delivery = new WebhookDelivery();
        delivery.setEndpointId(endpoint.getId());
        delivery.setEndpointUrl(endpoint.getUrl());
        delivery.setEventType(eventType);
        delivery.setBusinessKey(businessKey);
        delivery.setPayload(payload);
        delivery.setStatus(WebhookDeliveryStatus.PENDING.name());
        delivery.setAttemptCount(0);
        delivery.setMaxRetries(endpoint.getMaxRetries() != null ? endpoint.getMaxRetries() : 3);
        return delivery;
    }

    /**
     * 记录投递失败，并根据剩余重试预算决定转入退避重试（RETRYING）或死信（DEAD）。
     *
     * @param delivery     投递记录
     * @param errorMessage 失败原因摘要
     */
    private void markFailed(WebhookDelivery delivery, String errorMessage) {
        int attempts = delivery.getAttemptCount() == null ? 1 : delivery.getAttemptCount();
        int maxRetries = delivery.getMaxRetries() == null ? 0 : Math.max(0, delivery.getMaxRetries());
        delivery.setLastError(truncate(errorMessage));

        if (attempts <= maxRetries) {
            long delaySeconds = resolveBackoffSeconds(attempts);
            Instant next = clock.instant().plusSeconds(delaySeconds);
            delivery.setStatus(WebhookDeliveryStatus.RETRYING.name());
            delivery.setNextRetryTime(Date.from(next));
        } else {
            delivery.setStatus(WebhookDeliveryStatus.DEAD.name());
            delivery.setNextRetryTime(null);
        }
        deliveryMapper.updateById(delivery);
    }

    /**
     * 计算第 N 次失败对应的指数退避等待秒数（默认 10s / 60s / 300s）。
     *
     * @param attemptNumber 当前已失败次数（从 1 开始）
     * @return 退避秒数
     */
    private long resolveBackoffSeconds(int attemptNumber) {
        List<Integer> schedule = properties.getRetryBackoffSeconds();
        if (schedule == null || schedule.isEmpty()) {
            return 60L;
        }
        int index = Math.min(Math.max(attemptNumber - 1, 0), schedule.size() - 1);
        Integer seconds = schedule.get(index);
        return seconds != null && seconds > 0 ? seconds : 60L;
    }

    /**
     * 截断过长的响应体或错误摘要，避免单条投递记录撑爆数据库字段。
     *
     * @param text 原始文本
     * @return 截断后文本
     */
    private String truncate(String text) {
        if (text == null || text.length() <= MAX_SUMMARY_LENGTH) {
            return text;
        }
        return text.substring(0, MAX_SUMMARY_LENGTH);
    }
}
