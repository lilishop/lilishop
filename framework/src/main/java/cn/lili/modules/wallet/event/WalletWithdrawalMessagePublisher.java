package cn.lili.modules.wallet.event;

import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.message.MessageSendCallbackBuilder;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dto.MemberWithdrawalMessage;
import cn.lili.rocketmq.tags.MemberTagsEnum;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

/**
 * 客户提现状态消息发布器
 * 统一封装提现申请、审核、打款及到账后的异步消息构造与投递，消除业务服务中的重复拼装与基础设施耦合。
 *
 * @author Bulbasaur
 * @since 2026-12-01
 */
@Component
@RequiredArgsConstructor
public class WalletWithdrawalMessagePublisher {

    /** 消息发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;
    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    /**
     * 异步发布提现状态变更消息到会员主题的提现标签。
     *
     * @param apply  提现申请记录，需包含申请ID、客户ID和申请金额
     * @param status 本次发布的提现状态枚举名
     */
    public void publish(MemberWithdrawApply apply, String status) {
        MemberWithdrawalMessage message = new MemberWithdrawalMessage();
        message.setMemberWithdrawApplyId(apply.getId());
        message.setStatus(status);
        message.setMemberId(apply.getMemberId());
        message.setPrice(apply.getApplyMoney());
        String destination = messageTopicProperties.getMemberTopic() + ":" + MemberTagsEnum.MEMBER_WITHDRAWAL.name();
        liliMessageTemplate.asyncSend(destination, message, MessageSendCallbackBuilder.commonCallback());
    }
}
