package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.CardKey;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.goods.mapper.CardKeyMapper;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.goods.service.GiftFulfillmentAlertPublisher;
import cn.lili.modules.goods.support.CardKeyAllocationSupport;
import cn.lili.modules.goods.support.CardKeyPoolSupport;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.enums.OrderPromotionTypeEnum;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.order.mapper.OrderItemMapper;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.serviceimpl.ECouponFulfillmentService;
import cn.lili.modules.order.order.support.ECouponOrderLifecycleSupport;
import cn.lili.modules.order.trade.entity.dos.OrderLog;
import cn.lili.modules.order.trade.service.OrderLogService;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.Collections;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * fulfillAfterPayment 履约分支单元测试。
 */
class CardKeyServiceImplFulfillTest {

    private CardKeyServiceImpl cardKeyService;
    private CardKeyAllocationSupport allocationSupport;
    private OrderMapper orderMapper;
    private ECouponOrderLifecycleSupport lifecycleSupport;
    private OrderItemMapper orderItemMapper;
    private OrderLogService orderLogService;
    private GiftFulfillmentAlertPublisher giftFulfillmentAlertPublisher;
    private CardKeyMapper cardKeyMapper;
    private GoodsSkuMapper goodsSkuMapper;
    private CardKeyPoolSupport cardKeyPoolSupport;

    /**
     * 初始化当前测试使用的MyBatis-Plus实体元数据。
     */
    @BeforeAll
    static void initEntityCache() {
        MapperBuilderAssistant assistant = new MapperBuilderAssistant(new MybatisConfiguration(), "");
        TableInfoHelper.initTableInfo(assistant, CardKey.class);
        TableInfoHelper.initTableInfo(assistant, Order.class);
        TableInfoHelper.initTableInfo(assistant, OrderItem.class);
    }

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        orderMapper = mock(OrderMapper.class);
        lifecycleSupport = mock(ECouponOrderLifecycleSupport.class);
        orderItemMapper = mock(OrderItemMapper.class);
        orderLogService = mock(OrderLogService.class);
        giftFulfillmentAlertPublisher = mock(GiftFulfillmentAlertPublisher.class);
        cardKeyMapper = mock(CardKeyMapper.class);
        goodsSkuMapper = mock(GoodsSkuMapper.class);
        cardKeyPoolSupport = mock(CardKeyPoolSupport.class);
        allocationSupport = spy(new CardKeyAllocationSupport(
                cardKeyMapper, orderMapper, orderItemMapper, goodsSkuMapper, cardKeyPoolSupport));
        ECouponFulfillmentService fulfillmentService = new ECouponFulfillmentService(
                orderMapper, allocationSupport, lifecycleSupport, giftFulfillmentAlertPublisher, orderLogService);
        cardKeyService = new CardKeyServiceImpl(
                cardKeyMapper, allocationSupport, fulfillmentService, cardKeyPoolSupport,
                null, null, null, null, orderMapper, null);
        when(cardKeyMapper.selectCount(any())).thenReturn(0L);
        when(cardKeyMapper.updateById(any(CardKey.class))).thenReturn(1);
        when(lifecycleSupport.complete(any())).thenReturn(true);
    }

    /**
     * 验证拼团订单付款后等待成团再交付卡密。
     */
    @Test
    void fulfillAfterPaymentWaitsForPintuanGroup() {
        Order order = pintuanOrder(OrderStatusEnum.PAID.name());
        when(orderMapper.selectForUpdateBySn("PT-001")).thenReturn(order);

        cardKeyService.fulfillAfterPayment("PT-001");

        verify(lifecycleSupport, never()).complete(any());
        verify(lifecycleSupport, never()).cancel(any(), any(), any(Boolean.class));
    }

    /**
     * 验证已完成的卡密订单不重复履约。
     */
    @Test
    void fulfillAfterPaymentSkipsWhenAlreadyCompleted() {
        Order order = purchaseTypeOrder(OrderStatusEnum.COMPLETED.name());
        when(orderMapper.selectForUpdateBySn("O001")).thenReturn(order);

        cardKeyService.fulfillAfterPayment("O001");

        verify(lifecycleSupport, never()).complete(any());
    }

    /**
     * 验证未付款的卡密订单不能履约。
     */
    @Test
    void fulfillAfterPaymentRejectsWhenPayStatusNotPaid() {
        Order order = purchaseTypeOrder(OrderStatusEnum.PAID.name());
        order.setPayStatus(PayStatusEnum.UNPAID.name());
        when(orderMapper.selectForUpdateBySn("O001")).thenReturn(order);

        cardKeyService.fulfillAfterPayment("O001");

        verify(lifecycleSupport, never()).complete(any());
    }

    /**
     * 验证购买类型卡密订单完成付款后履约流程。
     */
    @Test
    void fulfillAfterPaymentCompletesPurchaseTypeOrder() {
        Order order = purchaseTypeOrder(OrderStatusEnum.PAID.name());
        when(orderMapper.selectForUpdateBySn("O001")).thenReturn(order);
        stubSuccessfulAllocate("O001", "sku-1");

        cardKeyService.fulfillAfterPayment("O001");

        verify(lifecycleSupport).complete("O001");
    }

    /**
     * 验证积分卡密订单完成付款后履约流程。
     */
    @Test
    void fulfillAfterPaymentCompletesPointsOrder() {
        Order order = purchaseTypeOrder(OrderStatusEnum.PAID.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.POINTS.name());
        when(orderMapper.selectForUpdateBySn("O001")).thenReturn(order);
        stubSuccessfulAllocate("O001", "sku-1");

        cardKeyService.fulfillAfterPayment("O001");

        verify(lifecycleSupport).complete("O001");
    }

    /**
     * 验证砍价卡密订单完成付款后履约流程。
     */
    @Test
    void fulfillAfterPaymentCompletesKanjiaOrder() {
        Order order = purchaseTypeOrder(OrderStatusEnum.PAID.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.KANJIA.name());
        when(orderMapper.selectForUpdateBySn("O001")).thenReturn(order);
        stubSuccessfulAllocate("O001", "sku-1");

        cardKeyService.fulfillAfterPayment("O001");

        verify(lifecycleSupport).complete("O001");
    }

    /**
     * 验证赠品卡密订单分配卡密并完成履约。
     */
    @Test
    void fulfillAfterPaymentAllocatesAndCompletesGiftOrder() {
        Order gift = giftOrder(OrderStatusEnum.PAID.name());
        when(orderMapper.selectForUpdateBySn("G001")).thenReturn(gift);
        stubSuccessfulAllocate("G001", "sku-gift");

        cardKeyService.fulfillAfterPayment("G001");

        verify(lifecycleSupport).complete("G001");
        verify(lifecycleSupport, never()).cancel(any(), any(), any());
    }

    /**
     * 验证赠品卡密履约失败时取消订单、记录日志且不退款。
     */
    @Test
    void fulfillAfterPaymentCancelsGiftWithoutRefundAndWritesLogs() {
        Order gift = giftOrder(OrderStatusEnum.PAID.name());
        Order parent = purchaseTypeOrder(OrderStatusEnum.COMPLETED.name());
        parent.setSn("P001");
        when(orderMapper.selectForUpdateBySn("G001")).thenReturn(gift);
        when(orderMapper.selectOne(any())).thenReturn(parent);
        OrderItem item = new OrderItem();
        item.setSkuId("sku-gift");
        item.setNum(1);
        item.setSn("gi-1");
        when(orderItemMapper.selectList(any())).thenReturn(List.of(item));
        GoodsSku sku = eCouponSku("sku-gift");
        when(goodsSkuMapper.selectById("sku-gift")).thenReturn(sku);
        when(cardKeyMapper.selectForAllocate("sku-gift", 1)).thenReturn(Collections.emptyList());
        doNothing().when(allocationSupport).voidOnSystemFailure("G001");

        cardKeyService.fulfillAfterPayment("G001");

        verify(lifecycleSupport).cancel(eq("G001"), eq("满赠电子卡券发放失败，赠品子单已取消，主订单不受影响"), eq(false));
        verify(giftFulfillmentAlertPublisher).onGiftFulfillmentFailure(eq(gift), eq(parent), any());
        ArgumentCaptor<OrderLog> logCaptor = ArgumentCaptor.forClass(OrderLog.class);
        verify(orderLogService, atLeastOnce()).save(logCaptor.capture());
        assertThat(logCaptor.getAllValues()).anyMatch(log -> log.getMessage().contains("赠品子单已取消"));
        assertThat(logCaptor.getAllValues()).anyMatch(log -> "P001".equals(log.getOrderSn()));
    }

    /**
     * 验证购买订单卡密分配失败时触发取消处理。
     */
    @Test
    void fulfillAfterPaymentCancelsWhenPurchaseAllocateFails() {
        Order order = purchaseTypeOrder(OrderStatusEnum.PAID.name());
        when(orderMapper.selectForUpdateBySn("O001")).thenReturn(order);
        OrderItem item = new OrderItem();
        item.setSkuId("sku-1");
        item.setNum(1);
        item.setSn("i-1");
        when(orderItemMapper.selectList(any())).thenReturn(List.of(item));
        when(goodsSkuMapper.selectById("sku-1")).thenReturn(eCouponSku("sku-1"));
        when(cardKeyMapper.selectForAllocate("sku-1", 1)).thenReturn(Collections.emptyList());
        doNothing().when(allocationSupport).voidOnSystemFailure("O001");

        cardKeyService.fulfillAfterPayment("O001");

        verify(allocationSupport, atLeastOnce()).voidOnSystemFailure("O001");
        verify(lifecycleSupport).cancel(eq("O001"), eq("库存不足，出库失败"), eq(true));
    }

    /**
     * 验证非卡密订单不执行卡密付款履约。
     */
    @Test
    void fulfillAfterPaymentSkipsNonECouponOrder() {
        Order order = purchaseTypeOrder(OrderStatusEnum.PAID.name());
        order.setOrderType(OrderTypeEnum.VIRTUAL.name());
        when(orderMapper.selectForUpdateBySn("O001")).thenReturn(order);

        cardKeyService.fulfillAfterPayment("O001");

        verify(lifecycleSupport, never()).complete(any());
    }

    /**
     * 模拟卡密分配成功的处理结果。
     *
     * @param orderSn 订单编号
     * @param skuId   SKU ID
     */
    private void stubSuccessfulAllocate(String orderSn, String skuId) {
        OrderItem item = new OrderItem();
        item.setSkuId(skuId);
        item.setNum(1);
        item.setSn("item-1");
        when(orderItemMapper.selectList(any())).thenReturn(List.of(item));
        when(goodsSkuMapper.selectById(skuId)).thenReturn(eCouponSku(skuId));
        CardKey cardKey = new CardKey();
        cardKey.setId("card-1");
        cardKey.setSkuId(skuId);
        when(cardKeyMapper.selectForAllocate(skuId, 1)).thenReturn(List.of(cardKey));
    }

    /**
     * 构造卡密商品SKU测试数据。
     *
     * @param skuId SKU ID
     * @return 卡密商品SKU测试数据
     */
    private GoodsSku eCouponSku(String skuId) {
        GoodsSku sku = new GoodsSku();
        sku.setId(skuId);
        sku.setGoodsType(GoodsTypeEnum.E_COUPON.name());
        return sku;
    }

    /**
     * 构造指定购买类型的卡密订单。
     *
     * @param status 测试状态
     * @return 指定购买类型的卡密订单
     */
    private Order purchaseTypeOrder(String status) {
        Order order = new Order();
        order.setSn("O001");
        order.setOrderType(OrderTypeEnum.E_COUPON.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.NORMAL.name());
        order.setParentOrderSn("");
        order.setOrderStatus(status);
        order.setPayStatus(PayStatusEnum.PAID.name());
        order.setMemberId("m1");
        return order;
    }

    /**
     * 构造卡密赠品订单测试数据。
     *
     * @param status 测试状态
     * @return 卡密赠品订单测试数据
     */
    private Order giftOrder(String status) {
        Order order = new Order();
        order.setSn("G001");
        order.setOrderType(OrderTypeEnum.E_COUPON.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.GIFT.name());
        order.setParentOrderSn("P001");
        order.setOrderStatus(status);
        order.setPayStatus(PayStatusEnum.PAID.name());
        order.setMemberId("m1");
        return order;
    }

    /**
     * 构造卡密拼团订单测试数据。
     *
     * @param status 测试状态
     * @return 卡密拼团订单测试数据
     */
    private Order pintuanOrder(String status) {
        Order order = new Order();
        order.setSn("PT-001");
        order.setOrderType(OrderTypeEnum.E_COUPON.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.PINTUAN.name());
        order.setOrderStatus(status);
        order.setPayStatus(PayStatusEnum.PAID.name());
        order.setMemberId("m1");
        return order;
    }

}
