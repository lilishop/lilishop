package cn.lili.modules.wallet;

import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.modules.message.entity.dto.NoticeMessageDTO;
import cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum;
import cn.lili.modules.wallet.entity.dos.MemberWallet;
import cn.lili.modules.wallet.event.WalletChangeEventListener;
import cn.lili.modules.wallet.event.WalletChangedEvent;
import cn.lili.modules.wallet.mapper.MemberWalletMapper;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatCode;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 余额变动通知监听器的队列异步投递验证
 */
class MemberWalletNotifyTest {

    private MemberWalletMapper walletMapper;
    private LiliMessageTemplate liliMessageTemplate;
    private WalletChangeEventListener listener;

    /**
     * 通过纯构造器初始化监听器模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        walletMapper = mock(MemberWalletMapper.class);
        liliMessageTemplate = mock(LiliMessageTemplate.class);
        MessageTopicProperties properties = mock(MessageTopicProperties.class);
        when(properties.getNoticeTopic()).thenReturn("notice-topic");

        MemberWallet wallet = new MemberWallet();
        wallet.setMemberWallet(new BigDecimal("180.00"));
        when(walletMapper.selectOne(any(Wrapper.class), eq(false))).thenReturn(wallet);

        listener = new WalletChangeEventListener(walletMapper, liliMessageTemplate, properties);
    }

    /**
     * 验证钱包变动事件向通知主题发布消息。
     */
    @Test
    void walletChangePublishesToNoticeTopic() {
        listener.onWalletChanged(new WalletChangedEvent("m1", new BigDecimal("100.00"), false));

        ArgumentCaptor<Object> payloadCaptor = ArgumentCaptor.forClass(Object.class);
        verify(liliMessageTemplate).asyncSend(eq("notice-topic"), payloadCaptor.capture(), any());
        NoticeMessageDTO dto = (NoticeMessageDTO) payloadCaptor.getValue();
        assertThat(dto.getNoticeMessageNodeEnum()).isEqualTo(NoticeMessageNodeEnum.WALLET_CHANGE);
        assertThat(dto.getMemberId()).isEqualTo("m1");
        assertThat(dto.getParameter()).containsEntry("income", "100.00")
                .containsEntry("expenditure", "0.00")
                .containsEntry("change_amount", "+100.00")
                .containsEntry("wallet_balance", "180.00");
        assertThat(dto.getPage()).isEqualTo("pages/mine/deposit/index");
    }

    /**
     * 验证钱包通知发布失败时不影响钱包变动流程。
     */
    @Test
    void walletChangeDoesNotThrowWhenPublishFails() {
        doThrow(new RuntimeException("redis down")).when(liliMessageTemplate)
                .asyncSend(any(), any(), any());

        assertThatCode(() -> listener.onWalletChanged(new WalletChangedEvent("m1", new BigDecimal("100.00"), true)))
                .doesNotThrowAnyException();
    }
}
