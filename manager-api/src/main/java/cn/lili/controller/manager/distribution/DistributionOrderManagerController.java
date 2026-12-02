package cn.lili.controller.manager.distribution;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.distribution.entity.dos.DistributionOrder;
import cn.lili.modules.distribution.entity.vos.DistributionOrderSearchParams;
import cn.lili.modules.distribution.service.DistributionOrderService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/**
 * 管理端,分销订单管理接口
 *
 * @author pikachu
 * @since 2020-03-14 23:04:56
 */
@RestController
@Tag(name = "管理端,分销订单管理接口")
@RequestMapping("/manager/distribution/order")
@RequiredArgsConstructor
public class DistributionOrderManagerController {

    /** 分销订单服务 */
    private final DistributionOrderService distributionOrderService;

    /**
     * 支付后未入账时人工补触发（MQ 不可用或 afterCommit 失败时使用）。
     *
     * @param orderSn 订单编号
     * @return 操作结果
     */
    @Operation(summary = "补偿处理订单分销奖励（支付后未入账时手动触发）")
    @PostMapping("/reprocess/{orderSn}")
    public ResultMessage<Object> reprocessRewards(
            @Parameter(description = "订单编号", required = true) @PathVariable String orderSn) {
        // 支付后未入账时人工补触发
        distributionOrderService.handlePaymentRewards(orderSn);
        return ResultUtil.success();
    }

    @Operation(summary = "通过id获取分销订单")
    @GetMapping("/get/{id}")
    public ResultMessage<DistributionOrder> get(
            @Parameter(description = "分销订单ID", required = true) @PathVariable String id) {

        return ResultUtil.data(distributionOrderService.getById(id));
    }


    @Operation(summary = "分页获取分销订单")
    @GetMapping("/getByPage")
    public ResultMessage<IPage<DistributionOrder>> getByPage(DistributionOrderSearchParams distributionOrderSearchParams) {

        return ResultUtil.data(distributionOrderService.getDistributionOrderPage(distributionOrderSearchParams));
    }
}
