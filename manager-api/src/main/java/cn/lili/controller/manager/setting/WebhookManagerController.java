package cn.lili.controller.manager.setting;

import cn.lili.common.aop.annotation.DemoSite;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import cn.lili.modules.webhook.entity.dos.WebhookDelivery;
import cn.lili.modules.webhook.entity.dto.WebhookEndpointSaveDTO;
import cn.lili.modules.webhook.entity.enums.WebhookEventType;
import cn.lili.modules.webhook.entity.vo.WebhookEndpointVO;
import cn.lili.modules.webhook.service.WebhookDispatcherService;
import cn.lili.modules.webhook.service.WebhookEndpointService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import jakarta.validation.Valid;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.DeleteMapping;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.PutMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.RestController;

import java.util.Arrays;
import java.util.List;
import java.util.Map;

/**
 * 平台运营端：Outbound Webhook 订阅端点、事件字典、连通性测试与死信重放管理接口。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@RestController
@Tag(name = "管理端,Outbound Webhook 开放事件接口")
@RequestMapping("/manager/setting/webhook")
@RequiredArgsConstructor
public class WebhookManagerController {

    /** Webhook 订阅端点服务 */
    private final WebhookEndpointService webhookEndpointService;
    /** Webhook 分发与重放服务 */
    private final WebhookDispatcherService webhookDispatcherService;

    /**
     * 查询系统支持的全部标准 Webhook 事件类型字典。
     *
     * @return 事件类型列表
     */
    @GetMapping("/events")
    @Operation(summary = "获取支持的 Webhook 事件类型列表")
    public ResultMessage<List<Map<String, String>>> listEventTypes() {
        List<Map<String, String>> events = Arrays.stream(WebhookEventType.values())
                .map(item -> Map.of("code", item.getCode(), "description", item.getDescription()))
                .toList();
        return ResultUtil.data(events);
    }

    /**
     * 查询全部 Webhook 订阅端点（签名密钥脱敏）。
     *
     * @return 订阅端点列表
     */
    @GetMapping("/endpoints")
    @Operation(summary = "查询 Webhook 订阅端点列表")
    public ResultMessage<List<WebhookEndpointVO>> listEndpoints() {
        return ResultUtil.data(webhookEndpointService.listEndpoints());
    }

    /**
     * 新增 Webhook 订阅端点。
     *
     * @param dto 端点配置参数
     * @return 创建后的脱敏端点信息
     */
    @DemoSite
    @SystemLogPoint(description = "新增 Webhook 订阅端点", customerLog = "'新增 Webhook 端点 name=' + #dto.name")
    @PostMapping("/endpoints")
    @Operation(summary = "新增 Webhook 订阅端点")
    public ResultMessage<WebhookEndpointVO> createEndpoint(@Valid @RequestBody WebhookEndpointSaveDTO dto) {
        return ResultUtil.data(webhookEndpointService.createEndpoint(dto));
    }

    /**
     * 更新指定 Webhook 订阅端点。
     *
     * @param id  端点 ID
     * @param dto 端点配置参数
     * @return 更新后的脱敏端点信息
     */
    @DemoSite
    @SystemLogPoint(description = "更新 Webhook 订阅端点", customerLog = "'更新 Webhook 端点 id=' + #id")
    @PutMapping("/endpoints/{id}")
    @Operation(summary = "更新 Webhook 订阅端点")
    public ResultMessage<WebhookEndpointVO> updateEndpoint(@PathVariable String id,
                                                           @Valid @RequestBody WebhookEndpointSaveDTO dto) {
        return ResultUtil.data(webhookEndpointService.updateEndpoint(id, dto));
    }

    /**
     * 删除指定 Webhook 订阅端点。
     *
     * @param id 端点 ID
     * @return 操作结果
     */
    @DemoSite
    @SystemLogPoint(description = "删除 Webhook 订阅端点", customerLog = "'删除 Webhook 端点 id=' + #id")
    @DeleteMapping("/endpoints/{id}")
    @Operation(summary = "删除 Webhook 订阅端点")
    public ResultMessage<Object> deleteEndpoint(@PathVariable String id) {
        webhookEndpointService.removeById(id);
        return ResultUtil.success();
    }

    /**
     * 向指定订阅端点发送一次连通性测试（{@code webhook.ping}）。
     *
     * @param id 端点 ID
     * @return 本次测试投递结果
     */
    @DemoSite
    @SystemLogPoint(description = "测试 Webhook 端点连通性", customerLog = "'测试 Webhook 端点 id=' + #id")
    @PostMapping("/endpoints/{id}/ping")
    @Operation(summary = "测试 Webhook 端点连通性")
    public ResultMessage<WebhookDelivery> pingEndpoint(@PathVariable String id) {
        return ResultUtil.data(webhookDispatcherService.sendTestPing(id));
    }

    /**
     * 分页查询 Webhook 投递记录与死信列表。
     *
     * @param endpointId  端点 ID（可选）
     * @param eventType   事件编码（可选）
     * @param status      投递状态（可选）
     * @param businessKey 业务单号（可选）
     * @param pageVO      分页参数
     * @return 投递记录分页
     */
    @GetMapping("/deliveries")
    @Operation(summary = "分页查询 Webhook 投递日志")
    public ResultMessage<IPage<WebhookDelivery>> queryDeliveries(
            @RequestParam(required = false) String endpointId,
            @RequestParam(required = false) String eventType,
            @RequestParam(required = false) String status,
            @RequestParam(required = false) String businessKey,
            PageVO pageVO) {
        return ResultUtil.data(webhookDispatcherService.queryDeliveries(
                endpointId, eventType, status, businessKey, pageVO));
    }

    /**
     * 手动重放指定历史失败或死信投递记录。
     *
     * @param id 投递记录 ID
     * @return 重放后的投递记录
     */
    @DemoSite
    @SystemLogPoint(description = "重放 Webhook 投递记录", customerLog = "'重放 Webhook 投递 id=' + #id")
    @PostMapping("/deliveries/{id}/replay")
    @Operation(summary = "重放失败或死信 Webhook 投递")
    public ResultMessage<WebhookDelivery> replayDelivery(@PathVariable String id) {
        return ResultUtil.data(webhookDispatcherService.replay(id));
    }
}
