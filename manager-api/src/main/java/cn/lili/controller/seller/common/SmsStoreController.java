package cn.lili.controller.seller.common;

import cn.lili.cache.limit.annotation.LimitPoint;
import cn.lili.cache.limit.enums.LimitTypeEnums;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.sms.SmsUtil;
import cn.lili.modules.verification.entity.enums.VerificationEnums;
import cn.lili.modules.verification.service.VerificationService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.Parameters;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.*;

/**
 * 短信验证码接口
 *
 * @author Chopper
 * @since 2020/11/26 15:41
 */
@RestController
@Tag(name = "短信验证码接口")
@RequestMapping("/store/common/sms")
@RequiredArgsConstructor
public class SmsStoreController {

    /** 短信发送工具 */
    private final SmsUtil smsUtil;
    /** 验证码校验服务 */
    private final VerificationService verificationService;

    // 短信为高成本外部资源，采用 fail-closed：单 IP 每分钟 10 次 + 单手机号每分钟 2 次（容忍 1 次滑块过期重试，防止跨 IP 短信轰炸）
    @LimitPoint(name = "sms_send_ip", key = "sms", period = 60, limit = 10, limitType = LimitTypeEnums.IP, failOpen = false)
    @LimitPoint(name = "sms_send_mobile", key = "sms_mobile", keyExpression = "#mobile", period = 60, limit = 2, limitType = LimitTypeEnums.CUSTOMER, failOpen = false)
    @Parameters({
            @Parameter(name = "mobile", description = "手机号"),
            @Parameter(name = "uuid", description = "uuid"),
    })
    @GetMapping("/{verificationEnums}/{mobile}")
    @Operation(summary = "发送短信验证码（单IP每分钟10次、单手机号每分钟2次）")
    public ResultMessage getSmsCode(
            @RequestHeader String uuid,
            @PathVariable String mobile,
            @PathVariable VerificationEnums verificationEnums) {
        verificationService.check(uuid, verificationEnums);
        smsUtil.sendSmsCode(mobile, verificationEnums, uuid);
        return ResultUtil.success(ResultCode.VERIFICATION_SEND_SUCCESS);
    }
}
