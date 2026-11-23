package cn.lili.modules.goods.service;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.*;
import cn.lili.modules.goods.mapper.*;
import cn.lili.modules.message.entity.dos.MemberMessage;
import cn.lili.modules.message.entity.dos.NoticeMessage;
import cn.lili.modules.message.service.MemberMessageService;
import cn.lili.modules.message.service.NoticeMessageService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.support.SimpleTransactionStatus;
import java.time.Duration;
import java.util.*;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 到货通知真实业务边界单元测试，覆盖幂等、取消、过期及站内信失败重试。
 * 事务管理器及数据库为模拟依赖，数据库唯一约束和回滚的集成验收另行执行。
 * @author Bulbasaur
 * @since 2026-11-22
 */
class GoodsArrivalNoticeServiceTest {
    private GoodsArrivalNoticeService service;
    private GoodsArrivalRegistrationMapper registrations;
    private GoodsArrivalEventMapper events;
    private GoodsSkuService skus;
    private GoodsMapper goods;
    private GoodsArrivalRestockMapper restocks;
    private MemberMessageService messages;
    private NoticeMessageService templates;
    private GoodsArrivalRegistration row;
    private GoodsSku sku;

    /** 准备一轮待发送的有效实物SKU登记，模拟短事务以测试状态和协作边界。 */
    @BeforeEach
    void setUp() {
        PlatformTransactionManager tx = mock(PlatformTransactionManager.class);
        when(tx.getTransaction(any())).thenAnswer(inv -> new SimpleTransactionStatus());
        service = new GoodsArrivalNoticeService(tx);
        registrations = mock(GoodsArrivalRegistrationMapper.class);
        events = mock(GoodsArrivalEventMapper.class);
        skus = mock(GoodsSkuService.class);
        goods = mock(GoodsMapper.class);
        restocks = mock(GoodsArrivalRestockMapper.class);
        messages = mock(MemberMessageService.class);
        templates = mock(NoticeMessageService.class);
        ReflectionTestUtils.setField(service, "registrations", registrations);
        ReflectionTestUtils.setField(service, "events", events);
        ReflectionTestUtils.setField(service, "skuService", skus);
        ReflectionTestUtils.setField(service, "goodsMapper", goods);
        ReflectionTestUtils.setField(service, "restocks", restocks);
        ReflectionTestUtils.setField(service, "memberMessages", messages);
        ReflectionTestUtils.setField(service, "noticeTemplates", templates);
        sku = new GoodsSku();
        sku.setId("sku"); sku.setGoodsId("goods"); sku.setGoodsType("PHYSICAL_GOODS");
        sku.setGoodsName("商品"); sku.setSimpleSpecs("红色 XL"); sku.setMarketEnable("UPPER"); sku.setAuthFlag("PASS");
        when(skus.getById("sku")).thenReturn(sku);
        when(registrations.lockSku("sku")).thenReturn(sku);
        when(skus.getStock("sku")).thenReturn(5);
        Goods spu = new Goods(); spu.setMarketEnable("UPPER"); spu.setAuthFlag("PASS");
        when(goods.selectById("goods")).thenReturn(spu);
        row = new GoodsArrivalRegistration();
        row.setId("registration"); row.setMemberId("member"); row.setSkuId("sku"); row.setGoodsId("goods");
        row.setActiveSlot(1); row.setStatus("PROCESSING"); row.setNoticeStatus("PENDING");
        row.setNoticeAttempts(0);
        row.setExpiresAt(new Date(System.currentTimeMillis() + Duration.ofHours(1).toMillis()));
        when(registrations.lockRegistration(row.getId())).thenReturn(row);
        when(registrations.selectDue(any(Date.class))).thenReturn(List.of(row));
        when(events.selectList(any())).thenReturn(List.of());
        NoticeMessage notice = new NoticeMessage(); notice.setNoticeStatus("OPEN"); notice.setNoticeTitle("到货提醒");
        notice.setNoticeContent("#{goods_name} / #{goods_specs}");
        when(templates.getOne(any(), eq(false))).thenReturn(notice);
        when(messages.save(any(MemberMessage.class))).thenReturn(true);
    }

    /** 重复调度不能重复写站内信；消息保留具体SKU及商品跳转依据。 */
    @Test
    void duplicateTicksSendOnlyOneNotice() {
        service.execute(); service.execute();
        var sent = org.mockito.ArgumentCaptor.forClass(MemberMessage.class);
        verify(messages, times(1)).save(sent.capture());
        assertThat(Long.parseLong(sent.getValue().getId())).isPositive();
        assertThat(sent.getValue().getBusinessId()).isEqualTo("sku");
        assertThat(sent.getValue().getMessageId()).isEqualTo("goods");
        assertThat(sent.getValue().getContent()).isEqualTo("商品 / 红色 XL");
        assertThat(row.getNoticeStatus()).isEqualTo("SUCCESS");
        assertThat(row.getActiveSlot()).isNull();
    }

    /** 新建登记仅通知SKU所属店铺，重复提交在SKU锁内直接返回，不重发消息。 */
    @Test
    void newRegistrationNotifiesOwningStoreOnlyOnce() {
        sku.setStoreId("owner-store");
        sku.setStoreName("所属店铺");
        when(skus.getStock("sku")).thenReturn(0);
        when(registrations.selectOne(any())).thenReturn(null, row);
        service.register("member", "sku");
        service.register("member", "sku");
        verify(registrations, times(1)).insert(any(GoodsArrivalRegistration.class));
        verify(templates, times(1)).storeNotice(startsWith("arrival-store-"), eq("owner-store"), eq("所属店铺"),
                eq(cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum.STORE_GOODS_ARRIVAL_REGISTERED),
                eq(Map.of("goods_name", "商品", "goods_specs", "红色 XL", "sku_id", "sku")));
    }

    /** 商户消息写入失败不吞异常，使外层登记事务回滚，整次请求可重试。 */
    @Test
    void storeNoticeFailurePropagatesToRegistrationTransaction() {
        when(skus.getStock("sku")).thenReturn(0);
        doThrow(new ServiceException("消息保存失败")).when(templates).storeNotice(anyString(), any(), any(), any(), anyMap());
        assertThatThrownBy(() -> service.register("member", "sku"))
                .isInstanceOf(ServiceException.class).hasMessage("消息保存失败");
    }

    /** 取消已提交后，迟到的任务不再启动任何渠道。 */
    @Test
    void cancelledRegistrationStopsLateTasks() {
        when(registrations.selectOne(any())).thenReturn(row);
        service.cancel("member", "sku"); service.execute();
        assertThat(row.getStatus()).isEqualTo("CANCELLED");
        assertThat(row.getActiveSlot()).isNull();
        verifyNoInteractions(messages);
    }

    /** 24小时右端不可发送；未通知轮次保持有效登记并等待新主动补货。 */
    @Test
    void expiredTaskReturnsToWaitingWithoutSending() {
        row.setExpiresAt(new Date(0));
        service.execute();
        assertThat(row.getStatus()).isEqualTo("WAITING");
        assertThat(row.getActiveSlot()).isEqualTo(1);
        assertThat(row.getNoticeStatus()).isEqualTo("EXPIRED");
        verifyNoInteractions(messages);
    }

    /** 补货很快售罄时不发失真通知，等待新的主动补货。 */
    @Test
    void soldOutAgainDoesNotSend() {
        when(skus.getStock("sku")).thenReturn(0);
        service.execute();
        assertThat(row.getStatus()).isEqualTo("WAITING");
        verifyNoInteractions(messages);
    }

    /** 商品下架会终止登记，不能继续通知。 */
    @Test
    void unavailableGoodsInvalidateRegistration() {
        sku.setMarketEnable("DOWN");
        service.execute();
        assertThat(row.getStatus()).isEqualTo("INVALID");
        assertThat(row.getActiveSlot()).isNull();
        verifyNoInteractions(messages);
    }

    /** 明确保存失败会重试；重试成功后后续调度不再重发。 */
    @Test
    void noticeFailureRetriesWithoutPrematureSuccess() {
        when(messages.save(any(MemberMessage.class))).thenReturn(false, true);
        service.execute();
        assertThat(row.getNoticeStatus()).isEqualTo("RETRY");
        assertThat(row.getStatus()).isEqualTo("PROCESSING");
        assertThat(row.getNoticeAttempts()).isEqualTo(1);
        row.setNoticeNextAt(new Date(0));
        service.execute(); service.execute();
        assertThat(row.getNoticeStatus()).isEqualTo("SUCCESS");
        verify(messages, times(2)).save(any(MemberMessage.class));
    }




    /** 首次加三次重试达到上限后停止，不无限循环发送。 */
    @Test
    void exhaustedNoticeRetriesStop() {
        when(messages.save(any(MemberMessage.class))).thenReturn(false);
        for (int i = 0; i < 5; i++) { row.setNoticeNextAt(new Date(0)); service.execute(); }
        assertThat(row.getNoticeAttempts()).isEqualTo(4);
        assertThat(row.getNoticeStatus()).isEqualTo("FAILED");
        verify(messages, times(4)).save(any(MemberMessage.class));
    }

    /** 有效登记存在时连点只返回原状态，不覆盖已接受的订阅授权。 */
    @Test
    void repeatedRegistrationDoesNotCreateAnotherRound() {
        when(registrations.selectOne(any())).thenReturn(row);
        assertThat(service.register("member", "sku").registered()).isTrue();
        verify(registrations, never()).insert(any(GoodsArrivalRegistration.class));
    }

    /** 库存恢复后后端拒绝新登记，不仅依赖页面按钮。 */
    @Test
    void inStockRegistrationIsRejected() {
        assertThatThrownBy(() -> service.register("member", "sku"))
                .isInstanceOf(ServiceException.class).hasMessageContaining("已有库存");
        verify(registrations, never()).insert(any(GoodsArrivalRegistration.class));
    }

    /** 1、5、30分钟退避以失败时刻计算，单位毫秒不会误用秒。 */
    @Test
    void retryScheduleUsesAgreedIntervals() {
        Date now = new Date(1000);
        assertThat(GoodsArrivalNoticeService.nextAttempt(now, 1).getTime()).isEqualTo(61000);
        assertThat(GoodsArrivalNoticeService.nextAttempt(now, 2).getTime()).isEqualTo(301000);
        assertThat(GoodsArrivalNoticeService.nextAttempt(now, 3).getTime()).isEqualTo(1801000);
    }

    /** 后台补货网络重试同一请求不会重复增加库存。 */
    @Test void repeatedRestockDoesNotIncreaseStockTwice() {
        GoodsArrivalRestock prior = new GoodsArrivalRestock();
        prior.setSkuId("sku"); prior.setQuantity(5); prior.setOperator("admin");
        when(restocks.selectById("request")).thenReturn(prior);
        service.restock("sku", 5, "admin", "request");
        verify(skus, never()).updateStocksByType(anyList(), any());
    }


    /** 补货登记范围取数据库序号快照，避免同时刻的新登记被旧事件选中。 */
    @Test void restockCapturesCommittedRegistrationBoundary() {
        when(registrations.registrationCutoff("sku")).thenReturn(42L);
        service.recordRestock(new cn.lili.modules.goods.support.GoodsArrivalSignal(this, "sku"));
        var event = org.mockito.ArgumentCaptor.forClass(GoodsArrivalEvent.class);
        verify(events).insert(event.capture());
        assertThat(event.getValue().getRegistrationCutoff()).isEqualTo(42L);
    }


    /** 采用普通SKU库存的虚拟商品也可登记，卡密及预约类型仍排除。 */
    @Test void normalVirtualGoodsCanRegister() {
        sku.setGoodsType("VIRTUAL_GOODS");
        when(skus.getStock("sku")).thenReturn(0);
        assertThat(service.register("member", "sku").registered()).isTrue();
        var saved = org.mockito.ArgumentCaptor.forClass(GoodsArrivalRegistration.class);
        verify(registrations).insert(saved.capture());
        assertThat(saved.getValue().getNoticeStatus()).isEqualTo("PENDING");
        assertThat(saved.getValue().getStatus()).isEqualTo("WAITING");
    }

    /** 同一补货请求ID不能改数量或跨操作人使用。 */
    @Test void restockRequestCannotChangePayload() {
        GoodsArrivalRestock prior = new GoodsArrivalRestock();
        prior.setSkuId("sku"); prior.setQuantity(5); prior.setOperator("admin");
        when(restocks.selectById("request")).thenReturn(prior);
        assertThatThrownBy(() -> service.restock("sku", 9, "other", "request")).isInstanceOf(ServiceException.class);
        verify(skus, never()).updateStocksByType(anyList(), any());
    }
}
