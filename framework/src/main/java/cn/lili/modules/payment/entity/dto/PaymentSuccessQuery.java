package cn.lili.modules.payment.entity.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.validation.constraints.NotBlank;
import jakarta.validation.constraints.Pattern;
import jakarta.validation.constraints.Size;
import lombok.Data;

/**
 * 支付成功页查询参数，仅传支付上下文，金额与资格由服务端订单记录确定。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@Data
public class PaymentSuccessQuery {
    @NotBlank
    @Size(max = 64)
    @Schema(description = "支付业务编号，ORDER对应li_order.sn，TRADE对应li_trade.sn")
    private String sn;
    @NotBlank
    @Pattern(regexp = "ORDER|TRADE|RECHARGE")
    @Schema(description = "支付上下文类型：ORDER单订单、TRADE合并交易、RECHARGE充值仅确认结果不推广")
    private String orderType;
    @NotBlank
    @Pattern(regexp = "H5|WECHAT_MP|APP")
    @Schema(description = "访问客户端：H5、WECHAT_MP微信小程序、APP")
    private String clientType;
}
