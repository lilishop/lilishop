package cn.lili.modules.webhook.service;

import cn.lili.modules.webhook.entity.dos.WebhookEndpoint;
import cn.lili.modules.webhook.entity.dto.WebhookEndpointSaveDTO;
import cn.lili.modules.webhook.entity.vo.WebhookEndpointVO;
import com.baomidou.mybatisplus.extension.service.IService;

import java.util.List;

/**
 * Webhook 订阅端点管理服务接口。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public interface WebhookEndpointService extends IService<WebhookEndpoint> {

    /**
     * 查询全部订阅端点列表（密钥脱敏返回）。
     *
     * @return 端点视图列表
     */
    List<WebhookEndpointVO> listEndpoints();

    /**
     * 新增 Webhook 订阅端点（执行 URL 防 SSRF 校验并在密钥留空时自动生成高熵密钥）。
     *
     * @param dto 端点参数
     * @return 脱敏后的端点视图
     */
    WebhookEndpointVO createEndpoint(WebhookEndpointSaveDTO dto);

    /**
     * 更新指定 Webhook 订阅端点（密钥留空时沿用原密钥，仍执行防 SSRF 校验）。
     *
     * @param id  端点 ID
     * @param dto 端点参数
     * @return 脱敏后的端点视图
     */
    WebhookEndpointVO updateEndpoint(String id, WebhookEndpointSaveDTO dto);

    /**
     * 查询当前所有已启用且订阅了指定事件类型的端点列表。
     *
     * @param eventType 事件编码（如 order.paid）
     * @return 匹配的启用端点列表
     */
    List<WebhookEndpoint> listEnabledForEvent(String eventType);

    /**
     * 判断订阅配置字符串是否匹配目标事件类型（支持逗号分隔与 {@code *} 通配符）。
     *
     * @param subscribedEvents 端点订阅配置
     * @param eventType        事件编码
     * @return {@code true} 表示匹配
     */
    boolean matchesEvent(String subscribedEvents, String eventType);
}
