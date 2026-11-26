package cn.lili.modules.wallet.entity.dto;

import java.math.BigDecimal;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

/**
 * 客户提现消息
 *
 * @author Bulbasaur
 * @since 2020/12/14 16:31
 */
@Data
public class MemberWithdrawalMessage {

    @Schema(description = "提现申请ID")
    private String memberWithdrawApplyId;

    @Schema(description = "提现金额快照，单位元，对应提现申请li_member_withdraw_apply.apply_money，审核及重试沿用原值")
    private BigDecimal price;

    @Schema(description = "客户id")
    private String memberId;

    @Schema(description = "提现状态，取值见WithdrawStatusEnum，状态闸门由原提现处理链控制")
    private String status;

    @Schema(description = "延迟重试次数")
    private Integer retryCount;

}
