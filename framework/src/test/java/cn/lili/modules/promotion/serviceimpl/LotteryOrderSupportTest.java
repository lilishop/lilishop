package cn.lili.modules.promotion.serviceimpl;

import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.entity.vo.AllowOperation;
import cn.lili.modules.order.order.entity.vo.OrderSimpleVO;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.mapper.OrderItemMapper;
import cn.lili.modules.order.order.mapper.TradeMapper;
import cn.lili.modules.order.trade.mapper.OrderLogMapper;
import cn.lili.modules.order.trade.entity.dos.OrderLog;
import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import cn.lili.modules.promotion.mapper.LotteryClaimMapper;
import cn.lili.modules.promotion.support.LotteryOrderSupport;
import cn.lili.modules.promotion.support.LotterySettlementSupport;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;
import java.math.BigDecimal;
import java.util.Date;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 奖品订单业务边界测试，覆盖零现金下单、防重、冻结地址、商家发货同步及收货唯一结算。
 * 使用模拟存储验证协作和失败边界，不代替MySQL真实并发、事务回滚或商家端发货验收。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class LotteryOrderSupportTest {
    private final OrderMapper orders = mock(OrderMapper.class);
    private final OrderItemMapper items = mock(OrderItemMapper.class);
    private final TradeMapper trades = mock(TradeMapper.class);
    private final OrderLogMapper logs = mock(OrderLogMapper.class);
    private final LotteryClaimMapper claims = mock(LotteryClaimMapper.class);
    private final LotterySettlementSupport settlements = mock(LotterySettlementSupport.class);
    private final LotteryOrderSupport support = new LotteryOrderSupport();
    private LotteryClaim claim;
    private Order order;

    /**
     * 初始化已提交冻结地址的商品奖及成功持久化桩，不调用真实付款或库存服务。
     */
    @BeforeEach
    void setup() {
        ReflectionTestUtils.setField(support, "orders", orders); ReflectionTestUtils.setField(support, "items", items);
        ReflectionTestUtils.setField(support, "trades", trades); ReflectionTestUtils.setField(support, "logs", logs);
        ReflectionTestUtils.setField(support, "claims", claims); ReflectionTestUtils.setField(support, "settlements", settlements);
        claim = new LotteryClaim(); claim.setId("claim"); claim.setMemberId("member"); claim.setStoreId("store");
        claim.setMemberName("会员"); claim.setStoreName("商家店铺"); claim.setActivityName("每日抽奖");
        claim.setGoodsId("goods"); claim.setSkuId("sku"); claim.setGoodsName("保温杯"); claim.setGoodsSpecs("红色");
        claim.setSettlementPrice(new BigDecimal("18.20")); claim.setStatus("PENDING_SHIPMENT");
        claim.setAddressId("address"); claim.setReceiverName("收件人"); claim.setReceiverMobile("13800000000");
        claim.setAddressPath("省,市,区"); claim.setAddressIdPath("1,2,3"); claim.setAddressDetail("冻结地址1号");
        when(orders.insert(any(Order.class))).thenReturn(1); when(items.insert(any(OrderItem.class))).thenReturn(1);
        when(trades.insert(any(Trade.class))).thenReturn(1); when(logs.insert(any(OrderLog.class))).thenReturn(1);
        when(orders.updateById(any(Order.class))).thenReturn(1); when(claims.updateById(any(LotteryClaim.class))).thenReturn(1);
        when(claims.lock("claim")).thenReturn(claim);
    }

    /**
     * 零现金奖品订单直接进入所属商家待发货列表，保存中奖售价和已冻结的收货地址。
     */
    @Test
    void createsPaidZeroCashOrderAndSingleItemFromSnapshots() {
        order = support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP);
        assertThat(order.getSn()).isEqualTo("LOclaim"); assertThat(claim.getOrderSn()).isEqualTo(order.getSn());
        assertThat(order.getStoreId()).isEqualTo("store"); assertThat(order.getMemberId()).isEqualTo("member");
        assertThat(order.getClientType()).isEqualTo("WECHAT_MP");
        assertThat(order.getPromotionId()).isEqualTo("claim"); assertThat(order.getOrderPromotionType()).isEqualTo("LOTTERY");
        assertThat(order.getPayStatus()).isEqualTo("PAID"); assertThat(order.getOrderStatus()).isEqualTo("UNDELIVERED");
        assertThat(order.getFlowPrice()).isZero(); assertThat(order.getFreightPrice()).isZero();
        assertThat(order.getGoodsPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(18.20D)); assertThat(order.getConsigneeDetail()).isEqualTo("冻结地址1号");
        ArgumentCaptor<OrderItem> item = ArgumentCaptor.forClass(OrderItem.class); verify(items).insert(item.capture());
        assertThat(item.getValue().getNum()).isEqualTo(1); assertThat(item.getValue().getFlowPrice()).isZero();
        assertThat(item.getValue().getAfterSaleStatus()).isEqualTo("EXPIRED"); assertThat(item.getValue().getSpecs()).contains("红色");
        verifyNoInteractions(settlements);
    }

    /**
     * 固定领奖主键防止同地址重试再写交易、订单或商品项。
     */
    @Test
    void repeatedClaimReusesOrderWithoutInsertingAgain() {
        order = support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP); when(orders.selectById("claim")).thenReturn(order);
        assertThat(support.create(claim, cn.lili.common.enums.ClientTypeEnum.APP)).isSameAs(order);
        assertThat(order.getClientType()).isEqualTo("WECHAT_MP");
        verify(orders).insert(any(Order.class)); verify(items).insert(any(OrderItem.class)); verify(trades).insert(any(Trade.class));
    }

    /**
     * 同一主键已有其他会员或商家订单时不冒认成幂等成功。
     */
    @Test
    void mismatchedOrderCannotBeReused() {
        order = support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP); order.setStoreId("other"); when(orders.selectById("claim")).thenReturn(order);
        assertThatThrownBy(() -> support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP)).hasMessageContaining("关联不一致");
    }

    /**
     * 未填地址和过期奖品不能直接生成订单。
     */
    @Test
    void invalidClaimStateCannotCreateOrder() {
        for (String state : new String[]{"PENDING_ADDRESS", "EXPIRED", "SHIPPED", "COMPLETED"}) {
            claim.setStatus(state); assertThatThrownBy(() -> support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP)).hasMessageContaining("收货地址");
        }
        verifyNoInteractions(orders, items, trades, logs);
    }

    /**
     * 商品项落库失败需要抛出异常交给外层事务回滚，不能返回成功订单编号。
     */
    @Test
    void failedItemWriteAbortsOrderCreation() {
        when(items.insert(any(OrderItem.class))).thenReturn(0);
        assertThatThrownBy(() -> support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP)).hasMessageContaining("订单创建失败");
        assertThat(claim.getOrderSn()).isNull(); verifyNoInteractions(logs);
    }

    /**
     * 商家通过已有订单发货后同步领奖物流，不另行预留库存或结算。
     */
    @Test
    void merchantShipmentUpdatesClaimInSameTransaction() {
        order = support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP); order.setLogisticsCode("sf"); order.setLogisticsName("顺丰");
        order.setLogisticsNo("SF123"); order.setLogisticsTime(new Date());
        support.shipped(order);
        assertThat(claim.getStatus()).isEqualTo("SHIPPED"); assertThat(claim.getLogisticsNo()).isEqualTo("SF123");
        verify(claims).updateById(claim); verifyNoInteractions(settlements);
    }

    /**
     * 普通订单收货入口与领奖收货入口共用锁顺序及唯一结算，重复完成不追加流水。
     */
    @Test
    void receiptLocksOrderThenClaimAndSettlesExactlyOnce() {
        order = support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP); order.setOrderStatus("DELIVERED"); claim.setStatus("SHIPPED");
        when(orders.selectForUpdateBySn("LOclaim")).thenReturn(order);
        doAnswer(call -> { claim.setSettlementFlowId("claim"); return null; }).when(settlements).credit(any(), any());
        support.complete(order); support.complete(order);
        assertThat(order.getOrderStatus()).isEqualTo("COMPLETED"); assertThat(claim.getStatus()).isEqualTo("COMPLETED");
        verify(settlements).credit(eq(claim), any()); verify(orders).updateById(order); verify(claims).updateById(claim);
        var sequence = inOrder(orders, claims); sequence.verify(orders).selectForUpdateBySn("LOclaim"); sequence.verify(claims).lock("claim");
    }

    /**
     * 尚未发货不能收货或提前结算。
     */
    @Test
    void receiptBeforeShipmentIsRejected() {
        order = support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP); when(orders.selectForUpdateBySn("LOclaim")).thenReturn(order);
        assertThatThrownBy(() -> support.complete(order)).hasMessageContaining("尚未发货"); verifyNoInteractions(settlements);
    }

    /**
     * 结算写入失败不先推进订单或领奖状态，允许外层事务整体重试。
     */
    @Test
    void settlementFailureDoesNotCompleteEitherRecord() {
        order = support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP); order.setOrderStatus("DELIVERED"); claim.setStatus("SHIPPED");
        when(orders.selectForUpdateBySn("LOclaim")).thenReturn(order);
        doThrow(new IllegalStateException("ledger failed")).when(settlements).credit(any(), any());
        assertThatThrownBy(() -> support.complete(order)).hasMessage("ledger failed");
        assertThat(order.getOrderStatus()).isEqualTo("DELIVERED"); assertThat(claim.getStatus()).isEqualTo("SHIPPED");
        verify(orders, never()).updateById(any(Order.class)); verify(claims, never()).updateById(any(LotteryClaim.class));
    }

    /**
     * 买家和商家列表、详情一致关闭取消付款改地址入口，保留发货、物流和收货能力。
     */
    @Test
    void lotteryOperationsAreConsistentOnListAndDetail() {
        order = support.create(claim, cn.lili.common.enums.ClientTypeEnum.WECHAT_MP); AllowOperation detail = new AllowOperation(order);
        OrderSimpleVO simple = new OrderSimpleVO(); simple.setOrderPromotionType("LOTTERY");
        simple.setOrderStatus("UNDELIVERED"); simple.setDeliverStatus("UNDELIVERED");
        for (AllowOperation operations : new AllowOperation[]{detail, new AllowOperation(simple)}) {
            assertThat(operations.getShip()).isTrue(); assertThat(operations.getCancel()).isFalse();
            assertThat(operations.getPay()).isFalse(); assertThat(operations.getEditConsignee()).isFalse();
            assertThat(operations.getFulfillNoDelivery()).isFalse();
        }
        order.setOrderStatus("DELIVERED"); order.setDeliverStatus("DELIVERED");
        assertThat(new AllowOperation(order).getRog()).isTrue();
    }
}
