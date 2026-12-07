package cn.lili.controller.manager.setting;

import cn.lili.common.aop.annotation.DemoSite;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.ResultMessage;
import cn.lili.message.MessageQueueAdminService;
import cn.lili.message.dto.DeadLetterBatchReplayDTO;
import cn.lili.message.vo.DeadLetterPageVO;
import cn.lili.message.vo.DeadLetterReplayResultVO;
import cn.lili.message.vo.MessageQueueOverviewVO;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.tags.Tag;
import jakarta.validation.Valid;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.DeleteMapping;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.RestController;

/**
 * 管理端：Redis Stream 异步消息队列运行概览、死信排查与原子重放运维接口。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
@RestController
@Tag(name = "管理端,异步消息队列与死信运维接口")
@RequestMapping("/manager/setting/mq")
@RequiredArgsConstructor
public class MessageQueueManagerController {

    /** 消息队列运维管理服务 */
    private final MessageQueueAdminService messageQueueAdminService;

    /**
     * 查询各业务 Stream 队列长度、Pending 未确认数、延时队列数、死信总数及当前实例发送端待补偿数。
     *
     * @return 队列运行概览
     */
    @GetMapping("/overview")
    @Operation(summary = "获取异步消息队列运行概览")
    public ResultMessage<MessageQueueOverviewVO> overview() {
        return ResultUtil.data(messageQueueAdminService.overview());
    }

    /**
     * 分页查询死信队列明细，支持按业务主题过滤。
     *
     * @param pageNumber 页码（默认 1）
     * @param pageSize   每页条数（默认 20，最大 100）
     * @param topic      可选业务主题过滤
     * @return 死信分页数据
     */
    @GetMapping("/dead-letters")
    @Operation(summary = "分页查询死信队列消息")
    public ResultMessage<DeadLetterPageVO> pageDeadLetters(
            @Parameter(description = "页码，从 1 开始") @RequestParam(defaultValue = "1") int pageNumber,
            @Parameter(description = "每页条数，1-100") @RequestParam(defaultValue = "20") int pageSize,
            @Parameter(description = "按业务主题精确过滤，可选") @RequestParam(required = false) String topic) {
        return ResultUtil.data(messageQueueAdminService.pageDeadLetters(pageNumber, pageSize, topic));
    }

    /**
     * 按 messageId 原子重放单条死信消息回原业务 Stream。
     *
     * @param messageId 消息唯一标识
     * @return 是否成功命中并重放
     */
    @DemoSite
    @SystemLogPoint(description = "重放单条死信消息", customerLog = "'重放死信 messageId=' + #messageId")
    @PostMapping("/dead-letters/{messageId}/replay")
    @Operation(summary = "单条死信原子重放回原业务 Stream")
    public ResultMessage<Boolean> replayById(
            @Parameter(description = "死信消息 messageId", required = true) @PathVariable String messageId) {
        return ResultUtil.data(messageQueueAdminService.replayById(messageId));
    }

    /**
     * 批量重放死信消息（支持按 messageIds 或按 topic，单次上限 100 条）。
     *
     * @param dto 批量重放参数
     * @return 批量重放统计结果
     */
    @DemoSite
    @SystemLogPoint(description = "批量重放死信消息", customerLog = "'批量重放死信 topic=' + (#dto.topic ?: '')")
    @PostMapping("/dead-letters/replay-batch")
    @Operation(summary = "批量重放死信消息（按 ID 列表或按主题，单次最多 100 条）")
    public ResultMessage<DeadLetterReplayResultVO> replayBatch(@Valid @RequestBody DeadLetterBatchReplayDTO dto) {
        return ResultUtil.data(messageQueueAdminService.replayBatch(dto));
    }

    /**
     * 按 messageId 原子删除单条已人工处理的死信消息。
     *
     * @param messageId 消息唯一标识
     * @return 是否成功删除
     */
    @DemoSite
    @SystemLogPoint(description = "删除单条死信消息", customerLog = "'删除死信 messageId=' + #messageId")
    @DeleteMapping("/dead-letters/{messageId}")
    @Operation(summary = "删除单条死信消息")
    public ResultMessage<Boolean> deleteById(
            @Parameter(description = "死信消息 messageId", required = true) @PathVariable String messageId) {
        return ResultUtil.data(messageQueueAdminService.deleteById(messageId));
    }

    /**
     * 清空全部死信队列消息。
     *
     * @return 清空前的死信条数
     */
    @DemoSite
    @SystemLogPoint(description = "清空死信队列", customerLog = "'清空全部死信消息'")
    @DeleteMapping("/dead-letters")
    @Operation(summary = "清空死信队列")
    public ResultMessage<Long> clearAllDeadLetters() {
        return ResultUtil.data(messageQueueAdminService.clearAllDeadLetters());
    }

    /**
     * 手动触发当前实例发送端待补偿消息的立即补发。
     *
     * @return 本次成功补发回 Redis 的消息条数
     */
    @DemoSite
    @SystemLogPoint(description = "手动补发本地待补偿消息", customerLog = "'手动触发发送端本地补偿队列补发'")
    @PostMapping("/compensation/flush")
    @Operation(summary = "手动补发当前实例发送端待补偿消息")
    public ResultMessage<Integer> flushPendingCompensations() {
        return ResultUtil.data(messageQueueAdminService.flushPendingCompensations());
    }
}
