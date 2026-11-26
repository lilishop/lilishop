package cn.lili.modules.payment.kit.dto;

import java.math.BigDecimal;
import io.swagger.v3.oas.annotations.media.Schema;

import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

/**
 * 已验签渠道通知或已授权内部支付的成功参数，金额用于服务端订单核验。
 *
 * @author Chopper
 * @version v1.0
 * 2021-04-27 16:24
 */
@Data
@AllArgsConstructor
@NoArgsConstructor
public class PaymentSuccessParams {

    @Schema(description = "支付方式，对应PaymentMethodEnum；仅接受已验签通知或已授权内部支付")
    private String paymentMethod;
    @Schema(description = "支付渠道交易流水号，重复通知据此识别同一笔支付")
    private String receivableNo;

    @Schema(description = "渠道实际支付金额，单位元；直接解析十进制金额或整数分，不经过浮点")
    private BigDecimal price;

    @Schema(description = "原支付业务类型及单号，关联订单、交易、充值或付费会员单")
    private PayParam payParam;
}
