package cn.lili.modules.webhook.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.webhook.config.WebhookProperties;
import cn.lili.modules.webhook.entity.dos.WebhookEndpoint;
import cn.lili.modules.webhook.entity.dto.WebhookEndpointSaveDTO;
import cn.lili.modules.webhook.entity.vo.WebhookEndpointVO;
import cn.lili.modules.webhook.mapper.WebhookEndpointMapper;
import cn.lili.modules.webhook.service.WebhookEndpointService;
import cn.lili.modules.webhook.support.WebhookSigner;
import cn.lili.modules.webhook.support.WebhookUrlValidator;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.extension.service.impl.ServiceImpl;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.stream.Collectors;

/**
 * Webhook 订阅端点管理服务实现。
 * 负责端点的防 SSRF 校验、签名密钥生成/脱敏及事件订阅匹配。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Service
@RequiredArgsConstructor
public class WebhookEndpointServiceImpl extends ServiceImpl<WebhookEndpointMapper, WebhookEndpoint>
        implements WebhookEndpointService {

    /** Webhook 回调地址防 SSRF 校验器 */
    private final WebhookUrlValidator urlValidator;
    /** Webhook 全局配置 */
    private final WebhookProperties properties;

    @Override
    public List<WebhookEndpointVO> listEndpoints() {
        List<WebhookEndpoint> list = this.list(new LambdaQueryWrapper<WebhookEndpoint>()
                .orderByDesc(WebhookEndpoint::getCreateTime));
        if (list == null) {
            return Collections.emptyList();
        }
        return list.stream().map(this::toVO).toList();
    }

    @Override
    public WebhookEndpointVO createEndpoint(WebhookEndpointSaveDTO dto) {
        urlValidator.validate(dto.getUrl());
        String normalizedEvents = normalizeSubscribedEvents(dto.getSubscribedEvents());

        WebhookEndpoint endpoint = new WebhookEndpoint();
        endpoint.setName(dto.getName().trim());
        endpoint.setUrl(dto.getUrl().trim());
        endpoint.setSecret(CharSequenceUtil.isNotBlank(dto.getSecret())
                ? dto.getSecret().trim()
                : WebhookSigner.generateSecret());
        endpoint.setSubscribedEvents(normalizedEvents);
        endpoint.setEnabled(dto.getEnabled() == null || dto.getEnabled());
        endpoint.setTimeoutMs(resolveTimeoutMs(dto.getTimeoutMs()));
        endpoint.setMaxRetries(resolveMaxRetries(dto.getMaxRetries()));
        endpoint.setRemark(dto.getRemark());
        this.save(endpoint);
        return toVO(endpoint);
    }

    @Override
    public WebhookEndpointVO updateEndpoint(String id, WebhookEndpointSaveDTO dto) {
        WebhookEndpoint existing = this.getById(id);
        if (existing == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 订阅端点不存在: " + id);
        }
        urlValidator.validate(dto.getUrl());
        String normalizedEvents = normalizeSubscribedEvents(dto.getSubscribedEvents());

        existing.setName(dto.getName().trim());
        existing.setUrl(dto.getUrl().trim());
        if (CharSequenceUtil.isNotBlank(dto.getSecret())) {
            existing.setSecret(dto.getSecret().trim());
        }
        existing.setSubscribedEvents(normalizedEvents);
        if (dto.getEnabled() != null) {
            existing.setEnabled(dto.getEnabled());
        }
        existing.setTimeoutMs(resolveTimeoutMs(dto.getTimeoutMs()));
        existing.setMaxRetries(resolveMaxRetries(dto.getMaxRetries()));
        existing.setRemark(dto.getRemark());
        this.updateById(existing);
        return toVO(existing);
    }

    @Override
    public List<WebhookEndpoint> listEnabledForEvent(String eventType) {
        if (CharSequenceUtil.isBlank(eventType)) {
            return Collections.emptyList();
        }
        List<WebhookEndpoint> enabled = this.list(new LambdaQueryWrapper<WebhookEndpoint>()
                .eq(WebhookEndpoint::getEnabled, true));
        if (enabled == null || enabled.isEmpty()) {
            return Collections.emptyList();
        }
        return enabled.stream()
                .filter(ep -> matchesEvent(ep.getSubscribedEvents(), eventType))
                .toList();
    }

    @Override
    public boolean matchesEvent(String subscribedEvents, String eventType) {
        if (CharSequenceUtil.isBlank(subscribedEvents) || CharSequenceUtil.isBlank(eventType)) {
            return false;
        }
        String target = eventType.trim().toLowerCase(Locale.ROOT);
        for (String item : subscribedEvents.split(",")) {
            String token = item.trim().toLowerCase(Locale.ROOT);
            if ("*".equals(token) || target.equals(token)) {
                return true;
            }
        }
        return false;
    }

    /**
     * 归一化并校验订阅事件列表（去重、去空白、转小写）。
     *
     * @param subscribedEvents 原始逗号分隔事件串
     * @return 归一化事件串
     */
    private String normalizeSubscribedEvents(String subscribedEvents) {
        if (CharSequenceUtil.isBlank(subscribedEvents)) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "请至少订阅一个 Webhook 事件");
        }
        String normalized = Arrays.stream(subscribedEvents.split(","))
                .map(String::trim)
                .filter(CharSequenceUtil::isNotBlank)
                .map(item -> item.toLowerCase(Locale.ROOT))
                .distinct()
                .collect(Collectors.joining(","));
        if (CharSequenceUtil.isBlank(normalized)) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "请至少订阅一个有效的 Webhook 事件");
        }
        return normalized;
    }

    /**
     * 计算合法的请求超时时间（单位毫秒）。
     *
     * @param timeoutMs 请求参数超时时间
     * @return 有效超时毫秒数
     */
    private int resolveTimeoutMs(Integer timeoutMs) {
        int value = timeoutMs != null ? timeoutMs : properties.getDefaultTimeoutMs();
        return Math.max(1000, Math.min(value, 30000));
    }

    /**
     * 计算合法的最大重试次数（0-6）。
     *
     * @param maxRetries 请求参数最大重试次数
     * @return 有效最大重试次数
     */
    private int resolveMaxRetries(Integer maxRetries) {
        int value = maxRetries != null ? maxRetries : 3;
        return Math.max(0, Math.min(value, 6));
    }

    /**
     * 将端点实体转换为脱敏视图对象。
     *
     * @param endpoint 端点实体
     * @return 脱敏端点视图
     */
    private WebhookEndpointVO toVO(WebhookEndpoint endpoint) {
        return WebhookEndpointVO.builder()
                .id(endpoint.getId())
                .name(endpoint.getName())
                .url(endpoint.getUrl())
                .maskedSecret(WebhookSigner.maskSecret(endpoint.getSecret()))
                .subscribedEvents(endpoint.getSubscribedEvents())
                .enabled(endpoint.getEnabled())
                .timeoutMs(endpoint.getTimeoutMs())
                .maxRetries(endpoint.getMaxRetries())
                .remark(endpoint.getRemark())
                .createTime(endpoint.getCreateTime())
                .build();
    }
}
