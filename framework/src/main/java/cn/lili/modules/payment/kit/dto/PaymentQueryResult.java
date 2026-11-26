package cn.lili.modules.payment.kit.dto;

import java.math.BigDecimal;
import io.swagger.v3.oas.annotations.media.Schema;

import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.io.Serializable;

/**
 * 支付渠道主动查单结果传输对象
 *
 * @author Bulbasaur
 * @since 2026-11-11
 */
@Data
@Builder
@NoArgsConstructor
@AllArgsConstructor
public class PaymentQueryResult implements Serializable {

    private static final long serialVersionUID = 1L;

    @Schema(description = "渠道订单是否存在，true存在、false无此交易记录")
    private Boolean exists;

    @Schema(description = "渠道是否已支付成功，true成功、false未支付或支付中或失败")
    private Boolean isPaid;

    @Schema(description = "渠道是否已关闭或撤销，true已关闭、false未关闭")
    private Boolean isClosed;

    @Schema(description = "支付渠道，对应PaymentMethodEnum，如WECHAT、ALIPAY")
    private String paymentMethod;

    @Schema(description = "渠道交易流水号，微信transaction_id或支付宝trade_no，用于识别重复支付")
    private String receivableNo;

    @Schema(description = "渠道实际支付金额，单位元；缺失或解析失败为null，由原业务流程核验")
    private BigDecimal totalAmount;

    @Schema(description = "渠道原始状态，微信如SUCCESS/NOTPAY/CLOSED，支付宝如TRADE_SUCCESS/WAIT_BUYER_PAY/TRADE_CLOSED")
    private String rawStatus;

    @Schema(description = "渠道查询错误信息，无错误时为空")
    private String errorMessage;
}
