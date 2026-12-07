package cn.lili.controller.seller.passport;


import cn.lili.cache.limit.annotation.LimitPoint;
import cn.lili.cache.limit.enums.LimitTypeEnums;
import cn.lili.common.aop.annotation.DemoSite;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.sms.SmsUtil;
import cn.lili.modules.verification.entity.enums.VerificationEnums;
import cn.lili.modules.verification.service.VerificationService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.security.crypto.bcrypt.BCryptPasswordEncoder;
import org.springframework.web.bind.annotation.*;

import jakarta.validation.constraints.NotNull;

/**
 * 店铺端,商家登录接口
 *
 * @author Chopper
 * @since 2020/12/22 15:02
 */

@RestController
@Tag(name = "店铺端,商家登录接口 ")
@RequestMapping("/store/passport/login")
@RequiredArgsConstructor
public class StorePassportController {

    /** 会员服务 */
    private final MemberService memberService;
    /** 短信发送工具 */
    private final SmsUtil smsUtil;
    /** 验证码校验服务 */
    private final VerificationService verificationService;

    @LimitPoint(name = "store_login", key = "store_login:", period = 60, limit = 20, limitType = LimitTypeEnums.IP)
    @Operation(description = "登录接口")
    @Parameter(name = "username", description = "用户名", required = true)
    @Parameter(name = "password", description = "密码", required = true)
    @PostMapping("/userLogin")
    public ResultMessage<Object> userLogin(@NotNull(message = "用户名不能为空") @RequestParam String username,
                                           @NotNull(message = "密码不能为空") @RequestParam String password, @RequestHeader String uuid) {
        if (verificationService.check(uuid, VerificationEnums.LOGIN)) {
            try {
                return ResultUtil.data(this.memberService.usernameStoreLogin(username, password));
            } catch (ServiceException e) {
                if (ResultCode.USER_PASSWORD_ERROR.equals(e.getResultCode()) || ResultCode.USER_PASSWORD_ERROR_LOCKED.equals(e.getResultCode())) {
                    return ResultUtil.error(e.getResultCode().code(), e.getMessage());
                }
                throw e;
            }
        } else {
            return ResultUtil.error(ResultCode.VERIFICATION_ERROR);
        }
    }

    @LimitPoint(name = "store_sms_login", key = "store_sms_login:", period = 60, limit = 20, limitType = LimitTypeEnums.IP)
    @Operation(description = "短信登录接口")
    @Parameter(name = "mobile", description = "手机号", required = true)
    @Parameter(name = "code", description = "验证码", required = true)
    @PostMapping("/smsLogin")
    public ResultMessage<Object> smsLogin(@NotNull(message = "手机号为空") @RequestParam String mobile,
                                          @NotNull(message = "验证码为空") @RequestParam String code,
                                          @RequestHeader String uuid) {
        if (smsUtil.verifyCode(mobile, VerificationEnums.LOGIN, uuid, code)) {
            return ResultUtil.data(memberService.mobilePhoneStoreLogin(mobile));
        } else {
            throw new ServiceException(ResultCode.VERIFICATION_SMS_CHECKED_ERROR);
        }
    }

    @Operation(description = "注销接口")
    @PostMapping("/logout")
    public ResultMessage<Object> logout() {
        this.memberService.logout(UserEnums.STORE);
        return ResultUtil.success();
    }

    @LimitPoint(name = "store_reset_mobile", key = "store_reset_mobile:", period = 60, limit = 10, limitType = LimitTypeEnums.IP)
    @Operation(description = "通过短信重置密码")
    @Parameter(name = "mobile", description = "手机号", required = true)
    @Parameter(name = "code", description = "验证码", required = true)
    @PostMapping("/resetByMobile")
    public ResultMessage<Member> resetByMobile(@NotNull(message = "手机号为空") @RequestParam String mobile,
                                               @NotNull(message = "验证码为空") @RequestParam String code,
                                               @RequestHeader String uuid) {
        //校验短信验证码是否正确
        if (smsUtil.verifyCode(mobile, VerificationEnums.FIND_USER, uuid, code)) {
            //校验是否通过手机号可获取客户,存在则将客户信息存入缓存，有效时间3分钟
            memberService.findByMobile(uuid, mobile);
            return ResultUtil.success();
        } else {
            throw new ServiceException(ResultCode.VERIFICATION_SMS_CHECKED_ERROR);
        }
    }
    @Operation(description = "修改密码")
    @Parameter(name = "password", description = "密码", required = true)
    @Parameter(name = "newPassword", description = "新密码", required = true)
    @PostMapping("/resetPassword")
    public ResultMessage<Object> resetByMobile(@NotNull(message = "密码为空") @RequestParam String password, @RequestHeader String uuid) {
        return ResultUtil.data(memberService.resetByMobile(uuid, password));
    }

    @Operation(description = "修改密码")
    @Parameter(name = "password", description = "旧密码", required = true)
    @Parameter(name = "newPassword", description = "新密码", required = true)
    @PostMapping("/modifyPass")
    public ResultMessage<Member> modifyPass(@NotNull(message = "旧密码不能为空") @RequestParam String password,
                                            @NotNull(message = "新密码不能为空") @RequestParam String newPassword) {
        AuthUser tokenUser = UserContext.requireCurrentUser();
        return ResultUtil.data(memberService.modifyPass(password, newPassword));
    }

    @LimitPoint(name = "store_refresh_token", key = "store_refresh_token:", period = 60, limit = 60, limitType = LimitTypeEnums.IP)
    @Operation(description = "刷新token")
    @Parameter(name = "refreshToken", description = "刷新token", required = true)
    @GetMapping("/refresh/{refreshToken}")
    public ResultMessage<Object> refreshToken(@NotNull(message = "刷新token不能为空") @PathVariable String refreshToken) {
        return ResultUtil.data(this.memberService.refreshStoreToken(refreshToken));
    }
}
