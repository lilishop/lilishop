package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.CardKey;
import cn.lili.modules.goods.entity.enums.CardKeyFulfillStatusEnum;
import cn.lili.modules.goods.entity.enums.CardKeyStatusEnum;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.enums.OrderPromotionTypeEnum;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.order.entity.vo.GiftECouponOrderSummaryVO;
import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.trade.entity.dos.OrderLog;
import cn.lili.modules.order.trade.service.OrderLogService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * enrichOrderDetail 卡密履约状态与满赠子单聚合测试。
 *
 * @author Mike
 * @date 2026-08-02
 */
class CardKeyServiceImplEnrichDetailTest {

    private CardKeyServiceImpl cardKeyService;
    private cn.lili.modules.goods.mapper.CardKeyMapper cardKeyMapper;
    private OrderMapper orderMapper;
    private OrderItemService orderItemService;

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        cardKeyMapper = mock(cn.lili.modules.goods.mapper.CardKeyMapper.class);
        orderMapper = mock(OrderMapper.class);
        orderItemService = mock(OrderItemService.class);
        cardKeyService = new CardKeyServiceImpl(
                cardKeyMapper, null, null, null, null, null, null,
                new cn.lili.modules.goods.util.CardKeySecretUtil(), orderMapper, orderItemService);
    }

    /**
     * 验证订单详情补充已交付卡密信息。
     */
    @Test
    void enrichOrderDetailReturnsDeliveredCardKeys() {
        Order order = purchaseECouponOrder(OrderStatusEnum.COMPLETED.name());
        order.setSn("O200");
        OrderItem item = orderItem("O200", "item-2");
        OrderDetailVO vo = new OrderDetailVO(order, List.of(item), List.of(), null);

        CardKey cardKey = new CardKey();
        cardKey.setCardNo("NO-001");
        cardKey.setCardSecret("secret-1");
        cardKey.setStatus(CardKeyStatusEnum.ALLOCATED.name());
        cardKey.setOrderItemSn("item-2");
        when(cardKeyMapper.selectList(any(Wrapper.class))).thenReturn(List.of(cardKey));

        cardKeyService.enrichOrderDetail(vo);

        OrderItem enriched = vo.getOrderItems().get(0);
        assertThat(enriched.getCardKeyFulfillStatus()).isEqualTo(CardKeyFulfillStatusEnum.DELIVERED.name());
        assertThat(enriched.getCardKeyDelivered()).isTrue();
        assertThat(enriched.getCardKeys()).hasSize(1);
        assertThat(enriched.getCardKeys().get(0).getCardNo()).isEqualTo("NO-001");
    }

    /**
     * 验证已取消的赠品子订单显示卡密交付失败。
     */
    @Test
    void enrichOrderDetailMarksGiftSubOrderFailedWhenCancelled() {
        Order giftOrder = giftOrder(OrderStatusEnum.CANCELLED.name(), "满赠电子卡券发放失败，赠品子单已取消，主订单不受影响");
        OrderItem item = orderItem("G001", "item-1");
        OrderDetailVO vo = new OrderDetailVO(giftOrder, List.of(item), List.of(), null);

        cardKeyService.enrichOrderDetail(vo);

        assertThat(vo.getOrderItems().get(0).getCardKeyFulfillStatus())
                .isEqualTo(CardKeyFulfillStatusEnum.FAILED.name());
        assertThat(vo.getOrderItems().get(0).getCardKeyFulfillMessage())
                .contains("主订单不受影响");
        assertThat(vo.getOrderItems().get(0).getCardKeyDelivered()).isFalse();
        assertThat(vo.getGiftECouponOrders()).isNull();
    }

    /**
     * 验证主订单详情汇总赠品子订单卡密信息。
     */
    @Test
    void enrichOrderDetailAggregatesGiftSubOrderOnParentOrder() {
        Order parent = normalOrder("P001");
        Order gift = giftOrder(OrderStatusEnum.CANCELLED.name(), "满赠电子卡券发放失败，赠品子单已取消，主订单不受影响");
        gift.setSn("G002");
        OrderItem parentItem = orderItem("P001", "pi-1");
        OrderItem giftItem = orderItem("G002", "gi-1");
        giftItem.setGoodsName("赠品卡密");
        giftItem.setSkuId("sku-gift");

        OrderDetailVO vo = new OrderDetailVO(parent, List.of(parentItem), List.of(), null);
        when(orderMapper.selectList(any())).thenReturn(List.of(gift));
        when(orderItemService.getByOrderSn("G002")).thenReturn(List.of(giftItem));

        cardKeyService.enrichOrderDetail(vo);

        assertThat(vo.getGiftECouponOrders()).hasSize(1);
        GiftECouponOrderSummaryVO summary = vo.getGiftECouponOrders().get(0);
        assertThat(summary.getOrderSn()).isEqualTo("G002");
        assertThat(summary.getGoodsName()).isEqualTo("赠品卡密");
        assertThat(summary.getCardKeyFulfillStatus()).isEqualTo(CardKeyFulfillStatusEnum.FAILED.name());
        assertThat(summary.getCardKeyDelivered()).isFalse();
    }

    /**
     * 验证已付款但未交付的购买订单显示待交付。
     */
    @Test
    void enrichOrderDetailMarksPendingForPaidPurchaseOrder() {
        Order order = purchaseECouponOrder(OrderStatusEnum.PAID.name());
        OrderItem item = orderItem("O100", "item-1");
        OrderDetailVO vo = new OrderDetailVO(order, List.of(item), List.of(), null);

        cardKeyService.enrichOrderDetail(vo);

        assertThat(vo.getOrderItems().get(0).getCardKeyFulfillStatus())
                .isEqualTo(CardKeyFulfillStatusEnum.PENDING.name());
        assertThat(vo.getOrderItems().get(0).getCardKeyFulfillMessage()).contains("发放中");
    }

    /**
     * 构造普通订单测试数据。
     *
     * @param sn 订单编号
     * @return 普通订单测试数据
     */
    private Order normalOrder(String sn) {
        Order order = new Order();
        order.setSn(sn);
        order.setOrderType(OrderTypeEnum.NORMAL.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.NORMAL.name());
        return order;
    }

    /**
     * 构造购买类型的卡密订单测试数据。
     *
     * @param status 测试状态
     * @return 购买类型的卡密订单测试数据
     */
    private Order purchaseECouponOrder(String status) {
        Order order = new Order();
        order.setSn("O100");
        order.setOrderType(OrderTypeEnum.E_COUPON.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.NORMAL.name());
        order.setOrderStatus(status);
        order.setPayStatus(PayStatusEnum.PAID.name());
        return order;
    }

    /**
     * 构造卡密赠品订单测试数据。
     *
     * @param status       测试状态
     * @param cancelReason 取消原因
     * @return 卡密赠品订单测试数据
     */
    private Order giftOrder(String status, String cancelReason) {
        Order order = new Order();
        order.setSn("G001");
        order.setParentOrderSn("P001");
        order.setOrderType(OrderTypeEnum.E_COUPON.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.GIFT.name());
        order.setOrderStatus(status);
        order.setPayStatus(PayStatusEnum.PAID.name());
        order.setCancelReason(cancelReason);
        return order;
    }

    /**
     * 构造订单项测试数据。
     *
     * @param orderSn 订单编号
     * @param sn      订单编号
     * @return 订单项测试数据
     */
    private OrderItem orderItem(String orderSn, String sn) {
        OrderItem item = new OrderItem();
        item.setOrderSn(orderSn);
        item.setSn(sn);
        return item;
    }
}
