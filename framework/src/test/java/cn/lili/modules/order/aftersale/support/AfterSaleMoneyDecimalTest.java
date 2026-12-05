package cn.lili.modules.order.aftersale.support;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.modules.appointment.service.AppointmentService;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.entity.dto.AfterSaleDTO;
import cn.lili.modules.order.aftersale.entity.dto.AfterSalePriceDetailDTO;
import cn.lili.modules.order.aftersale.mapper.AfterSaleMapper;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.common.utils.SpringContextUtil;
import cn.lili.modules.order.order.service.StoreFlowService;
import cn.lili.modules.payment.kit.Payment;
import cn.lili.modules.payment.kit.RefundSupport;
import cn.lili.modules.promotion.service.GiftCardCashService;
import cn.lili.modules.promotion.service.PickupCardOrderService;
import cn.lili.modules.promotion.support.GiftCardCashTradeSupport;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 售后十进制退款预算、按件尾差、礼品卡比例及历史缓存兼容回归，不连接数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class AfterSaleMoneyDecimalTest {

    /** 高精度样本核对已有退款扣减与多退一分拒绝，不代表数据库允许的金额范围。 */
    @Test
    void validatesRemainingBudgetWithoutLosingCents() {
        OrderService orders = mock(OrderService.class);
        AfterSaleValidationSupport support = support(orders, mock(OrderItemService.class));
        AfterSaleMapper mapper = mock(AfterSaleMapper.class);
        AfterSale prior = new AfterSale();
        prior.setActualRefundPrice(new BigDecimal("0.01"));
        when(mapper.selectList(any())).thenReturn(List.of(prior));
        Order order = new Order();
        order.setFlowPrice(new BigDecimal("90071992547409.91"));
        when(orders.getBySn("order")).thenReturn(order);
        AfterSale current = new AfterSale();
        current.setOrderSn("order");
        current.setOrderItemSn("item");
        current.setSn("current");
        current.setFlowPrice(order.getFlowPrice());
        support.validateReviewRefundPrice(mapper, current, new BigDecimal("90071992547409.90"));
        assertThatThrownBy(() -> support.validateReviewRefundPrice(mapper, current, new BigDecimal("90071992547409.91")))
                .isInstanceOf(cn.lili.common.exception.ServiceException.class);
    }

    /** 保留先按单件落分后乘数量，以及最后商品直接使用剩余额度的原有顺序。 */
    @Test
    void preservesUnitRoundingAndFinalRefundRemainder() {
        OrderService orders = mock(OrderService.class);
        OrderItemService items = mock(OrderItemService.class);
        AfterSaleMapper mapper = mock(AfterSaleMapper.class);
        AfterSaleValidationSupport support = support(orders, items);
        Order order = new Order();
        order.setMemberId("buyer");
        OrderItem item = new OrderItem();
        item.setSn("item");
        item.setOrderSn("order");
        item.setNum(3);
        item.setReturnGoodsNumber(0);
        item.setFlowPrice(new BigDecimal("0.10"));
        when(orders.getBySn("order")).thenReturn(order);
        when(items.getBySn("item")).thenReturn(item);
        when(mapper.selectList(any())).thenReturn(List.of());
        AfterSaleDTO dto = new AfterSaleDTO();
        dto.setOrderItemSn("item");
        dto.setNum(2);
        AuthUser user = new AuthUser();
        user.setId("buyer");
        user.setRole(UserEnums.MEMBER);
        try (var users = mockStatic(UserContext.class)) {
            users.when(UserContext::getCurrentUser).thenReturn(user);
            assertThat(support.buildNewAfterSale(mapper, dto).getApplyRefundPrice()).isEqualByComparingTo("0.06");
            AfterSale prior = new AfterSale();
            prior.setActualRefundPrice(new BigDecimal("0.06"));
            when(mapper.selectList(any())).thenReturn(List.of(prior));
            item.setReturnGoodsNumber(2);
            dto.setNum(1);
            assertThat(support.buildNewAfterSale(mapper, dto).getApplyRefundPrice()).isEqualByComparingTo("0.04");
        }
    }

    /** 礼品卡按件数比例仅在最终落分，不能把单件金额先舍为零再乘数量。 */
    @Test
    void roundsGiftCardRefundOnlyAfterQuantityRatio() {
        OrderItemService items = mock(OrderItemService.class);
        OrderItem item = new OrderItem();
        item.setNum(3);
        PriceDetailDTO detail = new PriceDetailDTO();
        detail.setGiftCardPrice(new BigDecimal("0.01"));
        item.setPriceDetailDTO(detail);
        when(items.getBySn("item")).thenReturn(item);
        AfterSale afterSale = new AfterSale();
        afterSale.setOrderItemSn("item");
        afterSale.setNum(2);
        afterSale.setActualRefundPrice(new BigDecimal("0.01"));
        BigDecimal limit = ReflectionTestUtils.invokeMethod(GiftCardCashTradeSupport.class, "resolveGiftCardRefundLimit", items, afterSale);
        assertThat(limit).isEqualByComparingTo("0.01");
    }

    /** 历史Double数字可读为十进制，null和旧构造器未初始化的券金额仍保持原约定。 */
    @Test
    void readsLegacyRefundAndAfterSaleMoneyWithoutDefaultingNull() {
        AfterSale afterSale = (AfterSale) legacy("cn.lili.modules.order.aftersale.entity.dos.AfterSale", "\"flowPrice\":0.29D,\"actualRefundPrice\":0.10D");
        RefundLog log = (RefundLog) legacy("cn.lili.modules.payment.entity.RefundLog", "\"totalAmount\":0.10D,\"payPrice\":0.29D");
        assertThat(afterSale.getFlowPrice()).isEqualByComparingTo("0.29");
        assertThat(afterSale.getActualRefundPrice()).isEqualByComparingTo("0.10");
        assertThat(afterSale.getApplyRefundPrice()).isNull();
        assertThat(log.getTotalAmount()).isEqualByComparingTo("0.10");
        assertThat(log.getPayPrice()).isEqualByComparingTo("0.29");
        assertThat(new AfterSalePriceDetailDTO().getGoodsPrice()).isZero();
        assertThat(new AfterSalePriceDetailDTO().getCouponPrice()).isNull();
    }

    /** 礼品卡先回卡后只对现金部分发起退款，全额回卡时不调用支付渠道。 */
    @Test
    void sendsOnlyDecimalCashRefundAndSkipsFullyRestoredCardAmount() {
        OrderService orders = mock(OrderService.class);
        StoreFlowService flows = mock(StoreFlowService.class);
        GiftCardCashService cards = mock(GiftCardCashService.class);
        Payment channel = mock(Payment.class);
        cn.lili.modules.payment.kit.PaymentPluginRegistry registry = new cn.lili.modules.payment.kit.PaymentPluginRegistry(
                java.util.Map.of("wechatPlugin", channel));
        RefundSupport support = new RefundSupport(flows, orders, cards, registry);
        Order order = new Order();
        order.setPaymentMethod("WECHAT");
        when(orders.getBySn("order")).thenReturn(order);
        AfterSale afterSale = new AfterSale();
        afterSale.setOrderSn("order");
        afterSale.setActualRefundPrice(new BigDecimal("0.39"));
        when(cards.resolveChannelRefundAfterGiftCardForAfterSale(afterSale)).thenReturn(new BigDecimal("0.29"), BigDecimal.ZERO);
        support.refund(afterSale);
        support.refund(afterSale);
        org.mockito.ArgumentCaptor<RefundLog> logs = org.mockito.ArgumentCaptor.forClass(RefundLog.class);
        verify(channel).refund(logs.capture());
        assertThat(logs.getValue().getTotalAmount()).isEqualByComparingTo("0.29");
        assertThat(logs.getValue().getPayPrice()).isEqualByComparingTo("0.29");
        verify(flows, times(2)).refundOrder(afterSale);
    }

    /**
     * 创建仅使用模拟依赖的售后预算支持类。
     * @param orders 订单服务
     * @param items 订单项服务
     * @return 售后预算支持类
     */
    private AfterSaleValidationSupport support(OrderService orders, OrderItemService items) {
        return new AfterSaleValidationSupport(orders, items, mock(AppointmentService.class), mock(PickupCardOrderService.class));
    }

    /**
     * 读取历史带Double后缀缓存。
     * @param type 对象完整类型名
     * @param fields 历史字段
     * @return 反序列化对象
     */
    private Object legacy(String type, String fields) {
        String json = "{\"@type\":\"" + type + "\"," + fields + "}";
        return new FastJsonRedisSerializer<>(Object.class).deserialize(json.getBytes(StandardCharsets.UTF_8));
    }
}
