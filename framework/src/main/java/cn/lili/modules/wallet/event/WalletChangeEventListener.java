package cn.lili.modules.wallet.event;

import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.utils.DateUtil;
import cn.lili.common.utils.StringUtils;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.modules.message.entity.dto.NoticeMessageDTO;
import cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum;
import cn.lili.modules.wallet.entity.dos.MemberWallet;
import cn.lili.modules.wallet.mapper.MemberWalletMapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;
import org.springframework.transaction.event.TransactionPhase;
import org.springframework.transaction.event.TransactionalEventListener;

import java.util.Date;
import java.util.HashMap;
import java.util.Map;

/**
 * 客户钱包余额变动通知监听器
 * 在余额变更事务提交后异步投递通知消息，保证事务回滚时不误发通知，且通知异常不影响主交易流程。
 *
 * @author Bulbasaur
 * @since 2026-12-01
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class WalletChangeEventListener {

    /** 客户余额存储层 */
    private final MemberWalletMapper memberWalletMapper;
    /** 消息发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;
    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    /**
     * 监听钱包余额变动事件并投递异步通知（事务提交后执行；无活跃事务时降级直接执行）。
     * 通知投递失败仅记录错误日志，不抛出异常。
     *
     * @param event 钱包余额变动领域事件
     */
    @TransactionalEventListener(phase = TransactionPhase.AFTER_COMMIT, fallbackExecution = true)
    public void onWalletChanged(WalletChangedEvent event) {
        if (event == null || StringUtils.isEmpty(event.memberId()) || event.money() == null) {
            return;
        }
        try {
            NoticeMessageDTO noticeMessageDTO = new NoticeMessageDTO();
            noticeMessageDTO.setMemberId(event.memberId());
            noticeMessageDTO.setNoticeMessageNodeEnum(NoticeMessageNodeEnum.WALLET_CHANGE);
            Map<String, String> params = new HashMap<>(8);
            String amountStr = String.format("%.2f", event.money().abs());
            params.put("income", event.isReduce() ? "0.00" : amountStr);
            params.put("expenditure", event.isReduce() ? amountStr : "0.00");
            params.put("change_amount", (event.isReduce() ? "-" : "+") + amountStr);
            params.put("wallet_balance", currentBalanceStr(event.memberId()));
            params.put("wallet_time", DateUtil.toString(new Date(), DateUtil.STANDARD_FORMAT));
            params.put("change_reason", "账户余额已变动，请进入我的钱包查看");
            noticeMessageDTO.setParameter(params);
            noticeMessageDTO.setPage("pages/mine/deposit/index");
            liliMessageTemplate.asyncSend(messageTopicProperties.getNoticeTopic(), noticeMessageDTO, null);
        } catch (Exception e) {
            log.error("余额变动消息投递异常", e);
        }
    }

    /**
     * 查询客户当前可用余额格式化文案（单位：元，保留两位小数），供通知参数展示。
     *
     * @param memberId 客户ID
     * @return 格式化后的余额文案，钱包不存在时返回 "0.00"
     */
    public String currentBalanceStr(String memberId) {
        MemberWallet latest = memberWalletMapper.selectOne(
                new QueryWrapper<MemberWallet>().eq("member_id", memberId), false);
        return latest != null && latest.getMemberWallet() != null
                ? String.format("%.2f", latest.getMemberWallet()) : "0.00";
    }
}
