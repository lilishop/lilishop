package cn.lili.controller.order;

import java.math.BigDecimal;

import cn.lili.cache.limit.annotation.LimitPoint;
import cn.lili.cache.limit.enums.LimitTypeEnums;
import cn.lili.common.aop.annotation.PreventDuplicateSubmissions;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.wallet.entity.dos.Recharge;
import cn.lili.modules.wallet.service.RechargeService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.Parameters;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.validation.annotation.Validated;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import jakarta.validation.constraints.Max;
import jakarta.validation.constraints.Min;

/**
 * 买家端,预存款充值记录接口
 *
 * @author paulG
 * @since 2020/11/16 10:07 下午
 */
@RestController
@Tag(name = "买家端,预存款充值记录接口")
@RequestMapping("/buyer/trade/recharge")
@Validated
@RequiredArgsConstructor
public class RechargeTradeBuyerController {

    /** 预存款充值服务 */
    private final RechargeService rechargeService;

    @LimitPoint(name = "buyer_wallet_recharge", key = "buyer_wallet_recharge", period = 60, limit = 10, limitType = LimitTypeEnums.USER)
    @PreventDuplicateSubmissions
    @PostMapping
    @Operation(summary = "创建余额充值订单")
    @Parameters({
            @Parameter(name = "price", description = "充值金额", required = true)
    })
    public ResultMessage<Recharge> create(
            @Max(value = 10000, message = "充值金额单次最多允许充值10000元")
            @Min(value = 1, message = "充值金额单次最少充值金额为1元")
            BigDecimal price) {
        Recharge recharge = this.rechargeService.recharge(price);
        return ResultUtil.data(recharge);
    }

}
