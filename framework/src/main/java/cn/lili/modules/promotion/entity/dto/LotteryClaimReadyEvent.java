package cn.lili.modules.promotion.entity.dto;

import io.swagger.v3.oas.annotations.media.Schema;

/**
 * 商品领奖创建完成事件，仅在中奖事务提交后尝试发送待领奖站内信。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
public record LotteryClaimReadyEvent(@Schema(description = "与li_lottery_record.id一致的领奖ID") String claimId) {
}
