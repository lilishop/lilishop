package cn.lili.modules.message.serviceimpl;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.message.entity.dos.Message;
import cn.lili.modules.message.entity.dos.NoticeMessage;
import cn.lili.modules.message.entity.dos.StoreMessage;
import cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum;
import cn.lili.modules.message.mapper.MessageMapper;
import cn.lili.modules.message.mapper.NoticeMessageTemplateMapper;
import cn.lili.modules.message.mapper.StoreMessageMapper;
import cn.lili.modules.message.service.MemberMessageService;
import cn.lili.modules.wechat.service.WechatMPMessageService;
import cn.lili.modules.wechat.service.WechatMessageService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.Map;

import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 商户缺货登记模板通知回归，验证开关、归属、转义、模板缺失及失败向外层事务传播。
 * 数据库依赖为模拟对象，真实跨表回滚需另行集成验收。
 *
 * @author Bulbasaur
 * @since 2026-11-23
 */
class StoreGoodsArrivalNoticeTest {
    private NoticeMessageTemplateMapper templateMapper;
    private MemberMessageService memberMessageService;
    private WechatMessageService wechatMessageService;
    private WechatMPMessageService wechatMPMessageService;
    private MessageMapper messages;
    private StoreMessageMapper receipts;
    private NoticeMessageServiceImpl service;
    private NoticeMessage template;

    /** 通过纯构造器装配真实模板渲染与模拟持久层，默认使用已配置的开启模板。 */
    @BeforeEach
    void setUp() {
        templateMapper = mock(NoticeMessageTemplateMapper.class);
        memberMessageService = mock(MemberMessageService.class);
        wechatMessageService = mock(WechatMessageService.class);
        wechatMPMessageService = mock(WechatMPMessageService.class);
        messages = mock(MessageMapper.class);
        receipts = mock(StoreMessageMapper.class);
        service = spy(new NoticeMessageServiceImpl(
                templateMapper, memberMessageService, wechatMessageService, wechatMPMessageService, messages, receipts));

        template = new NoticeMessage();
        template.setNoticeTitle("自定义标题");
        template.setNoticeContent("#{goods_name} / #{goods_specs} / #{sku_id}");
        template.setNoticeStatus("OPEN");
        when(templateMapper.selectOne(any(), eq(false))).thenReturn(template);
        when(messages.insert(any(Message.class))).thenReturn(1);
        when(receipts.insert(any(StoreMessage.class))).thenReturn(1);
    }

    /** 参数由后端传入，使用HTML文本转义且仅给指定店铺生成一条未读收件关系。 */
    @Test
    void configuredTemplateTargetsOnlyOwningStoreAndEscapesProductText() {
        send();
        var message = ArgumentCaptor.forClass(Message.class);
        var receipt = ArgumentCaptor.forClass(StoreMessage.class);
        verify(messages).insert(message.capture());
        verify(receipts).insert(receipt.capture());
        assertThat(Long.parseLong(message.getValue().getId())).isPositive();
        assertThat(message.getValue().getTitle()).isEqualTo("自定义标题");
        assertThat(message.getValue().getContent()).isEqualTo("&lt;img&gt; / 红色 / sku");
        assertThat(message.getValue().getMessageClient()).isEqualTo("store");
        assertThat(message.getValue().getMessageRange()).isEqualTo("APPOINT");
        assertThat(receipt.getValue().getStoreId()).isEqualTo("owner-store");
        assertThat(receipt.getValue().getMessageId()).isEqualTo(message.getValue().getId());
        assertThat(receipt.getValue().getId()).isEqualTo(message.getValue().getId());
        assertThat(receipt.getValue().getStatus()).isEqualTo("UN_READY");
        verify(templateMapper, never()).insert(any(NoticeMessage.class));
    }

    /** 关闭模板后不写消息，不重新初始化或改回运营保存的开启状态。 */
    @Test
    void closedTemplateRemainsClosedAndSendsNothing() {
        template.setNoticeStatus("CLOSE");
        send();
        verifyNoInteractions(messages, receipts);
        verify(templateMapper, never()).insert(any(NoticeMessage.class));
        assertThat(template.getNoticeStatus()).isEqualTo("CLOSE");
    }

    /** 模板仅由SQL初始化；缺失时跳过商家通知，不写模板且不影响客户登记。 */
    @Test
    void missingTemplateIsSkippedWithoutAutomaticInitialization() {
        when(templateMapper.selectOne(any(), eq(false))).thenReturn(null);
        send();
        verifyNoInteractions(messages, receipts);
        verify(templateMapper, never()).insert(any(NoticeMessage.class));
    }

    /** 收件关系写入失败须抛出，不能留下登记成功但店铺收不到消息的半提交。 */
    @Test
    void failedReceiptThrowsForCallingTransactionToRollback() {
        when(receipts.insert(any(StoreMessage.class))).thenReturn(0);
        assertThatThrownBy(this::send).isInstanceOf(ServiceException.class).hasMessageContaining("商户站内信保存失败");
    }

    /** 缺少所属店铺时拒绝发送，不扩大为全店铺广播，也不生成空归属消息。 */
    @Test
    void missingStoreIsRejectedBeforeTemplateOrMessageWrites() {
        assertThatThrownBy(() -> service.storeNotice("business", null, "店铺",
                NoticeMessageNodeEnum.STORE_GOODS_ARRIVAL_REGISTERED, Map.of())).isInstanceOf(ServiceException.class);
        verifyNoInteractions(messages, receipts);
    }

    /** 首版未接入外部渠道，后端拒绝伪开启短信、公众号及小程序，保留站内信配置。 */
    @Test
    void unimplementedChannelsCannotBeEnabledViaApi() {
        when(templateMapper.selectById("template")).thenReturn(template);
        for (String scene : new String[]{"GOODS_ARRIVAL", "STORE_GOODS_ARRIVAL_REGISTERED"}) {
            template.setSceneCode(scene);
            for (String channel : new String[]{"SMS", "WECHAT_OA", "WECHAT_MP"}) {
                assertThat(service.updateChannelSwitch("template", channel, "OPEN")).isFalse();
            }
            assertThat(service.updateSmsTemplate("template", "code", "OPEN")).isFalse();
            assertThat(service.updateWechatOaTemplate("template", "code", true)).isFalse();
            assertThat(service.updateWechatMpTemplate("template", "code", true)).isFalse();
        }
        verify(templateMapper, never()).updateById(any(NoticeMessage.class));
    }

    /** 聚合模板页不再加载旧库残留的到货微信模板，避免将历史配置误认为仍可用渠道。 */
    @Test
    void arrivalAggregateIgnoresLegacyWechatTemplates() {
        template.setSceneCode("GOODS_ARRIVAL");
        var page = new com.baomidou.mybatisplus.extension.plugins.pagination.Page<NoticeMessage>();
        page.setRecords(java.util.List.of(template));
        doReturn(page).when(service).getMessageTemplate(any(), eq("MEMBER"));
        var result = service.getMessageTemplateAggregatePage(new cn.lili.common.vo.PageVO(), "MEMBER");
        assertThat(result.getRecords()).hasSize(1);
        assertThat(result.getRecords().getFirst().getWechatOa()).isNull();
        assertThat(result.getRecords().getFirst().getWechatMp()).isNull();
        verifyNoInteractions(wechatMessageService, wechatMPMessageService);
    }

    /** 执行一条固定业务凭据的缺货登记商户通知。 */
    private void send() {
        service.storeNotice("arrival-store-registration", "owner-store", "所属店铺",
                NoticeMessageNodeEnum.STORE_GOODS_ARRIVAL_REGISTERED,
                Map.of("goods_name", "<img>", "goods_specs", "红色", "sku_id", "sku"));
    }
}
