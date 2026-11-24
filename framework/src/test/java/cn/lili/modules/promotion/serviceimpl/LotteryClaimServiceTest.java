package cn.lili.modules.promotion.serviceimpl;

import cn.lili.modules.member.entity.dos.MemberAddress;
import cn.lili.modules.member.service.MemberAddressService;
import cn.lili.modules.message.entity.dos.MemberMessage;
import cn.lili.modules.message.service.MemberMessageService;
import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import cn.lili.modules.promotion.mapper.LotteryClaimMapper;
import cn.lili.modules.promotion.support.LotteryGoodsSupport;
import cn.lili.modules.promotion.support.LotteryOrderSupport;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.system.entity.dos.Logistics;
import cn.lili.modules.system.service.LogisticsService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;
import java.time.Clock;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.Date;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 商品领奖边界测试，覆盖归属、14天截止、地址冻结、发货及确认幂等、通知失败重试和过期库存释放。
 * 使用模拟存储，不代表真实数据库行锁、跨资源补偿或事务回滚集成验收。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class LotteryClaimServiceTest {
    private final LotteryClaimMapper claims = mock(LotteryClaimMapper.class);
    private final MemberAddressService addresses = mock(MemberAddressService.class);
    private final MemberMessageService messages = mock(MemberMessageService.class);
    private final LotteryOrderSupport lotteryOrders = mock(LotteryOrderSupport.class);
    private final OrderService orderService = mock(OrderService.class);
    private final LotteryGoodsSupport goods = mock(LotteryGoodsSupport.class);
    private final LotteryClaimServiceImpl service = new LotteryClaimServiceImpl();
    private final Instant instant = Instant.parse("2026-11-24T04:00:00Z");
    private LotteryClaim row;
    private MemberAddress address;

    /**
     * 固定时钟、本人地址及领奖记录，不连接数据库或缓存。
     */
    @BeforeEach
    void setup() {
        ReflectionTestUtils.setField(service, "claims", claims); ReflectionTestUtils.setField(service, "addresses", addresses);
        ReflectionTestUtils.setField(service, "messages", messages);
        ReflectionTestUtils.setField(service, "goods", goods);
        ReflectionTestUtils.setField(service, "lotteryOrders", lotteryOrders);
        ReflectionTestUtils.setField(service, "orderService", orderService);
        doAnswer(call -> { LotteryClaim value = call.getArgument(0); if (!"PENDING_ADDRESS".equals(value.getStatus())) value.setOrderSn("LOclaim"); return null; }).when(lotteryOrders).attach(any());
        when(lotteryOrders.create(any(), any())).thenAnswer(call -> { ((LotteryClaim)call.getArgument(0)).setOrderSn("LOclaim"); return null; });
        ReflectionTestUtils.setField(service, "clock", Clock.fixed(instant, ZoneOffset.UTC));
        row = new LotteryClaim(); row.setId("claim"); row.setMemberId("member"); row.setSkuId("sku"); row.setStatus("PENDING_ADDRESS");
        row.setActivityName("每日好运"); row.setPrizeName("保温杯"); row.setDeadline(Date.from(instant.plusSeconds(1)));
        when(claims.lock("claim")).thenReturn(row); when(claims.selectById("claim")).thenReturn(row);
        when(claims.updateById(any(LotteryClaim.class))).thenReturn(1);
        address = new MemberAddress(); address.setId("address"); address.setMemberId("member"); address.setName("张三"); address.setMobile("13812345678");
        address.setConsigneeAddressPath("北京市,北京市,朝阳区"); address.setConsigneeAddressIdPath("1,2,3"); address.setDetail("测试路1号");
        when(addresses.getMemberAddress("address")).thenReturn(address);
    }

    /**
     * 本人地址保存快照后冻结，同地址重试不再读取已变化的地址簿。
     */
    @Test
    void claimFreezesAddressAndSameRequestIsIdempotent() {
        assertThat(service.claim("claim", "member", "address", cn.lili.common.enums.ClientTypeEnum.WECHAT_MP).getStatus()).isEqualTo("PENDING_SHIPMENT");
        address.setName("李四");
        assertThat(service.claim("claim", "member", "address", cn.lili.common.enums.ClientTypeEnum.WECHAT_MP).getReceiverName()).isEqualTo("张三");
        verify(addresses).getMemberAddress("address"); verifyNoInteractions(goods);
        assertThatThrownBy(() -> service.claim("claim", "member", "other", cn.lili.common.enums.ClientTypeEnum.WECHAT_MP)).hasMessageContaining("不能更改");
    }

    /**
     * 查询和写入都不得读取或变更他人奖品，即使请求原本可幂等返回。
     */
    @Test
    void ownershipIsCheckedBeforeIdempotentReturn() {
        row.setStatus("COMPLETED"); row.setAddressId("address");
        assertThatThrownBy(() -> service.detail("claim", "other")).hasMessageContaining("不属于");
        assertThatThrownBy(() -> service.claim("claim", "other", "address", cn.lili.common.enums.ClientTypeEnum.WECHAT_MP)).hasMessageContaining("不属于");
        assertThatThrownBy(() -> service.receive("claim", "other")).hasMessageContaining("不属于");
        verifyNoInteractions(addresses, goods);
    }

    /**
     * 地址必须归属当前会员，前端传入地址ID不是可信资格。
     */
    @Test
    void foreignAddressIsRejected() {
        address.setMemberId("other");
        assertThatThrownBy(() -> service.claim("claim", "member", "address", cn.lili.common.enums.ClientTypeEnum.WECHAT_MP)).hasMessageContaining("不属于");
        verify(claims, never()).updateById(any(LotteryClaim.class));
    }

    /**
     * 截止时刻不可提交，读取即时显示过期但不修改持久化记录或依赖Redis。
     */
    @Test
    void exactDeadlineRejectsAddressAndProjectsExpiry() {
        row.setDeadline(Date.from(instant));
        assertThatThrownBy(() -> service.claim("claim", "member", "address", cn.lili.common.enums.ClientTypeEnum.WECHAT_MP)).hasMessageContaining("超过14天");
        assertThat(service.detail("claim", "member").getStatus()).isEqualTo("EXPIRED");
        assertThat(row.getStatus()).isEqualTo("PENDING_ADDRESS");
        verifyNoInteractions(addresses, goods);
    }

    /**
     * 到期仅归还一次，重复任务不重复释放商品。
     */
    @Test
    void expiryReleasesStockExactlyOnce() {
        row.setDeadline(Date.from(instant));
        service.expire("claim"); service.expire("claim");
        assertThat(row.getStatus()).isEqualTo("EXPIRED"); verify(goods).release("sku", "claim");
    }

    /**
     * 库存释放失败保留待处理状态，不先关记录吞掉重试机会。
     */
    @Test
    void failedReleaseDoesNotCloseClaim() {
        row.setDeadline(Date.from(instant)); doThrow(new IllegalStateException("offline")).when(goods).release("sku", "claim");
        assertThatThrownBy(() -> service.expire("claim")).hasMessage("offline");
        assertThat(row.getStatus()).isEqualTo("PENDING_ADDRESS"); verify(claims, never()).updateById(any(LotteryClaim.class));
    }

    /**
     * 已填地址可在期限之后发货，同物流重试返回原结果，不二次扣库存。
     */
    @Test
    void submittedAddressCanShipAfterDeadline() {
        row.setStatus("PENDING_SHIPMENT"); row.setDeadline(Date.from(instant.minusSeconds(1)));
        when(orderService.delivery("LOclaim", "SF123", "sf")).thenAnswer(call -> { row.setStatus("SHIPPED"); row.setLogisticsId("sf"); row.setLogisticsNo("SF123"); return null; });
        service.expire("claim");
        assertThat(service.ship("claim", "sf", "SF123").getStatus()).isEqualTo("SHIPPED");
        service.ship("claim", "sf", "SF123");
        verify(orderService).delivery("LOclaim", "SF123", "sf"); verifyNoInteractions(goods);
        assertThatThrownBy(() -> service.ship("claim", "sf", "SF456")).hasMessageContaining("不允许覆盖");
    }

    /**
     * 未填地址或过期记录不可发货，非法运单也不能绕过。
     */
    @Test
    void shippingRequiresSubmittedAddressAndValidTracking() {
        assertThatThrownBy(() -> service.ship("claim", "sf", "SF123")).hasMessageContaining("订单");
        assertThatThrownBy(() -> service.ship("claim", "sf", "<script>")).hasMessageContaining("有效物流");
        row.setStatus("EXPIRED");
        assertThatThrownBy(() -> service.ship("claim", "sf", "SF123")).hasMessageContaining("不能发货");
    }

    /**
     * 站内信使用固定领奖关联和北京时间期限，成功后不重复发送。
     */
    @Test
    void noticeHasBusinessLinkAndIsSentOnce() {
        when(messages.save(any(MemberMessage.class))).thenReturn(true);
        service.notifyPending("claim"); service.notifyPending("claim");
        ArgumentCaptor<MemberMessage> message = ArgumentCaptor.forClass(MemberMessage.class);
        verify(messages).save(message.capture());
        assertThat(message.getValue().getId()).isEqualTo("claim");
        assertThat(message.getValue().getBusinessType()).isEqualTo("LOTTERY_CLAIM");
        assertThat(message.getValue().getBusinessId()).isEqualTo("claim");
        assertThat(message.getValue().getContent()).contains("2026-11-24 12:00:01");
    }

    /**
     * 消息写入失败不标记完成，下一次执行仍可成功补发。
     */
    @Test
    void failedNoticeCanRetry() {
        when(messages.save(any(MemberMessage.class))).thenReturn(false, true);
        assertThatThrownBy(() -> service.notifyPending("claim")).hasMessageContaining("站内信失败");
        assertThat(row.getNoticeSent()).isFalse();
        service.notifyPending("claim"); assertThat(row.getNoticeSent()).isTrue();
    }

    /**
     * 已提交地址或已到期时不再发送填写地址提醒。
     */
    @Test
    void noticeSkipsSubmittedAndExpiredPrizes() {
        row.setStatus("PENDING_SHIPMENT"); service.notifyPending("claim");
        row.setStatus("PENDING_ADDRESS"); row.setDeadline(Date.from(instant)); service.notifyPending("claim");
        verifyNoInteractions(messages);
    }

    /**
     * 仅已发货奖品可确认收货，重复确认不重复更新。
     */
    @Test
    void receiveRequiresShippedStatusAndIsIdempotent() {
        assertThatThrownBy(() -> service.receive("claim", "member")).hasMessageContaining("尚未发货");
        doAnswer(call -> { row.setStatus("COMPLETED"); return null; }).when(orderService).complete("LOclaim");
        row.setStatus("SHIPPED"); service.receive("claim", "member"); service.receive("claim", "member");
        assertThat(row.getStatus()).isEqualTo("COMPLETED");
        verify(orderService).complete("LOclaim");
        verify(claims, never()).updateById(any(LotteryClaim.class));
    }
    /**
     * 入账失败不得先完成领奖，保留原状态供事务重试。
     */
    @Test
    void failedSettlementDoesNotCompleteReceipt() {
        row.setStatus("SHIPPED");
        doThrow(new IllegalStateException("ledger failed")).when(orderService).complete("LOclaim");
        assertThatThrownBy(() -> service.receive("claim", "member")).hasMessage("ledger failed");
        assertThat(row.getStatus()).isEqualTo("SHIPPED");
        verify(claims, never()).updateById(any(LotteryClaim.class));
    }
}
