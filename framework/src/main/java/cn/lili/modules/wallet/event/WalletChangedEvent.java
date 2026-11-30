package cn.lili.modules.wallet.event;

import java.math.BigDecimal;

/**
 * 客户钱包余额变动领域事件
 * 用于将余额账本核心写入与下游消息通知解耦，避免钱包服务反向依赖消息模板或事务回滚后误发通知。
 *
 * @param memberId 客户ID
 * @param money    变动金额（单位：元，正数）
 * @param isReduce 是否为扣减（true-扣减/冻结，false-增加/解冻）
 * @author Bulbasaur
 * @since 2026-12-01
 */
public record WalletChangedEvent(String memberId, BigDecimal money, boolean isReduce) {
}
