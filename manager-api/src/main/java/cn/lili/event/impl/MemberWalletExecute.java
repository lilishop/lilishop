package cn.lili.event.impl;


import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.event.MemberWithdrawalEvent;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.entity.dto.MemberWithdrawalMessage;
import cn.lili.modules.wallet.entity.enums.DepositServiceTypeEnum;
import cn.lili.modules.wallet.entity.enums.WithdrawStatusEnum;
import cn.lili.modules.wallet.service.MemberWithdrawApplyService;
import cn.lili.modules.wallet.service.MemberWalletService;
import cn.lili.rocketmq.tags.MemberTagsEnum;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import cn.lili.message.LiliMessageTemplate;
import org.springframework.messaging.Message;
import org.springframework.messaging.support.MessageBuilder;
import org.springframework.stereotype.Service;

/**
 * 客户钱包提现事件处理器
 *
 * @author Chopper
 * @since 2020-07-03 11:20
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class MemberWalletExecute implements MemberWithdrawalEvent {

    private static final int WITHDRAWAL_DELAY_TIME_LEVEL = 5;
    private static final int WITHDRAWAL_RETRY_LIMIT = 1;

    /** 客户余额服务 */
    private final MemberWalletService memberWalletService;
    /** 客户提现申请服务 */
    private final MemberWithdrawApplyService memberWithdrawApplyService;
    /** 消息发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;
    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    @Override
    public void memberWithdrawal(MemberWithdrawalMessage memberWithdrawalMessage) {
        switch (WithdrawStatusEnum.valueOf(memberWithdrawalMessage.getStatus())) {
            case VIA_AUDITING:
                MemberWithdrawApply memberWithdrawApply = memberWithdrawApplyService.getById(memberWithdrawalMessage.getMemberWithdrawApplyId());
                if (memberWithdrawApply == null) {
                    this.retryWithdrawalLater(memberWithdrawalMessage);
                    break;
                }
                //状态闸门：防止 MQ 重投导致重复打款
                if (!WithdrawStatusEnum.VIA_AUDITING.name().equals(memberWithdrawApply.getApplyStatus())) {
                    log.info("提现申请已处理，跳过重复打款，withdrawApplyId={}, status={}",
                            memberWithdrawApply.getId(), memberWithdrawApply.getApplyStatus());
                    break;
                }
                memberWithdrawApplyService.withdrawal(memberWithdrawalMessage.getMemberWithdrawApplyId());
                break;
            case SUCCESS:
                //提现成功扣减冻结金额
                memberWalletService.reduceFrozen(
                        new MemberWalletUpdateDTO(memberWithdrawalMessage.getPrice(), memberWithdrawalMessage.getMemberId(), "余额提现成功",
                                DepositServiceTypeEnum.WALLET_WITHDRAWAL.name()));
                break;
            case ERROR:
                //提现失败解冻余额至可用余额
                memberWalletService.increaseWithdrawal(new MemberWalletUpdateDTO(memberWithdrawalMessage.getPrice(),
                        memberWithdrawalMessage.getMemberId(), "微信转账失败，提现金额已退回", DepositServiceTypeEnum.WALLET_WITHDRAWAL.name()));
                break;
            case FAIL_AUDITING:
                //审核拒绝解冻余额至可用余额
                memberWalletService.increaseWithdrawal(new MemberWalletUpdateDTO(memberWithdrawalMessage.getPrice(),
                        memberWithdrawalMessage.getMemberId(), "提现审核未通过，冻结金额已退回", DepositServiceTypeEnum.WALLET_WITHDRAWAL.name()));
                break;
            default:
                break;
        }
    }

    private void retryWithdrawalLater(MemberWithdrawalMessage memberWithdrawalMessage) {
        int retryCount = memberWithdrawalMessage.getRetryCount() == null ? 0 : memberWithdrawalMessage.getRetryCount();
        if (retryCount >= WITHDRAWAL_RETRY_LIMIT) {
            log.error("?????????????????????????withdrawApplyId={}", memberWithdrawalMessage.getMemberWithdrawApplyId());
            return;
        }
        memberWithdrawalMessage.setRetryCount(retryCount + 1);
        String destination = messageTopicProperties.getMemberTopic() + ":" + MemberTagsEnum.MEMBER_WITHDRAWAL.name();
        Message<MemberWithdrawalMessage> message = MessageBuilder.withPayload(memberWithdrawalMessage).build();
        liliMessageTemplate.syncSend(destination, message, 3000, WITHDRAWAL_DELAY_TIME_LEVEL);
        log.warn("???????????1??????withdrawApplyId={}, retryCount={}",
                memberWithdrawalMessage.getMemberWithdrawApplyId(), memberWithdrawalMessage.getRetryCount());
    }
}
