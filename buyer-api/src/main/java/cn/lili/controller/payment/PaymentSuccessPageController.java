package cn.lili.controller.payment;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.payment.entity.dto.PaymentSuccessQuery;
import cn.lili.modules.payment.entity.vo.PaymentSuccessViewVO;
import cn.lili.modules.payment.service.PaymentSuccessPageService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import jakarta.validation.Valid;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.*;

/**
 * 买家支付成功页接口，服务端核验当前买家的支付记录后返回推荐与推广内容。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@RestController
@RequiredArgsConstructor
@Tag(name = "买家端,支付成功页")
@RequestMapping("/buyer/payment/success-page")
public class PaymentSuccessPageController {
    private final PaymentSuccessPageService service;

    /**
     * 查询支付结果及页面内容，不接受前端金额和成功状态。
     * @param query 支付上下文
     * @return 当前买家的安全页面视图
     */
    @GetMapping
    @Operation(summary = "查询支付成功页")
    public ResultMessage<PaymentSuccessViewVO> view(@Valid PaymentSuccessQuery query) {
        return ResultUtil.data(service.view(query));
    }
}
