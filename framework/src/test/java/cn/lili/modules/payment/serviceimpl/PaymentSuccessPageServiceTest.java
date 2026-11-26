package cn.lili.modules.payment.serviceimpl;

import cn.lili.common.exception.ServiceException;
import cn.hutool.json.JSONUtil;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.mapper.AfterSaleMapper;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.mapper.OrderItemMapper;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.TradeService;
import cn.lili.modules.payment.entity.dto.PaymentSuccessQuery;
import cn.lili.modules.payment.entity.vo.PaymentSuccessPromotionVO;
import cn.lili.modules.payment.support.PaymentSuccessSettings;
import cn.lili.modules.system.entity.dto.PaymentSuccessSetting;
import cn.lili.modules.wallet.entity.dos.Recharge;
import cn.lili.modules.wallet.mapper.RechargeMapper;
import org.junit.jupiter.api.*;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.*;
import org.mockito.junit.jupiter.MockitoExtension;

import java.math.BigDecimal;
import java.time.Duration;
import java.util.*;

import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 支付成功页真实风险回归：跨账号、待支付、合并实付展示、无金额限制、退款退出、时段和充值隔离。
 *
 * @author Bulbasaur
 * @since 2026-11-19
 */
@ExtendWith(MockitoExtension.class)
class PaymentSuccessPageServiceTest {
    @Mock private OrderService orders;
    @Mock private TradeService trades;
    @Mock private OrderItemMapper items;
    @Mock private AfterSaleMapper afterSales;
    @Mock private PaymentSuccessSettings settings;
    @Mock private RechargeMapper recharges;
    @InjectMocks private PaymentSuccessPageServiceImpl service;
    private MockedStatic<UserContext> context;
    private PaymentSuccessSetting config;

    /** 固定当前买家，所有订单与交易均须归属此账号。 */
    @BeforeEach void openContext() {
        context = mockStatic(UserContext.class);
        context.when(UserContext::getCurrentUser).thenReturn(AuthUser.builder().id("buyer-1").build());
        config = new PaymentSuccessSetting();
        config.setPromotionEnabled(true);
        config.setStartTime(System.currentTimeMillis() - 60_000);
        config.setEndTime(System.currentTimeMillis() + 60_000);
    }

    /** 释放线程上下文，避免测试之间串账号。 */
    @AfterEach void closeContext() { context.close(); }

    /** 他人订单不能通过成功页查询金额或推荐。 */
    @Test void rejectsOtherBuyersOrder() {
        Order order = order("one", 128); order.setMemberId("buyer-2");
        when(orders.getBySn("one")).thenReturn(order);
        assertThatThrownBy(() -> service.view(query("one", "ORDER"))).isInstanceOf(ServiceException.class);
        verifyNoInteractions(settings, items, afterSales);
    }

    /** 合并支付也必须先验证交易所有者，不允许只凭交易号查询。 */
    @Test void rejectsOtherBuyersTrade() {
        Trade trade = new Trade(); trade.setMemberId("buyer-2");
        when(trades.getBySn("trade")).thenReturn(trade);
        assertThatThrownBy(() -> service.view(query("trade", "TRADE"))).isInstanceOf(ServiceException.class);
        verifyNoInteractions(settings, items, afterSales);
    }

    /** 前端成功回调不代表支付已确认，未支付订单不得返回推荐或推广。 */
    @Test void pendingPaymentDoesNotExposeContent() {
        Order order = order("one", 128); order.setPayStatus("UNPAID");
        when(orders.getBySn("one")).thenReturn(order);
        var result = service.view(query("one", "ORDER"));
        assertThat(result.getStatus()).isEqualTo("PENDING");
        assertThat(result.getAmount()).isEqualByComparingTo("0");
        assertThat(result.getPromotion()).isNull();
        verifyNoInteractions(settings, items, afterSales);
    }

    /** 关闭订单不再误显示支付成功。 */
    @Test void closedOrderIsNotPendingOrPaid() {
        Order order = order("one", 128); order.setPayStatus("CANCEL"); order.setOrderStatus("CANCELLED");
        when(orders.getBySn("one")).thenReturn(order);
        assertThat(service.view(query("one", "ORDER")).getStatus()).isEqualTo("CLOSED");
        verifyNoInteractions(settings);
    }

    /**
     * 取消金额限制后，已确认的零元及小额支付同样可推广，历史高门槛不能继续拦截。
     * @param amount 订单实付，单位元
     */
    @ParameterizedTest
    @ValueSource(doubles = {0.0, 0.01, 99.99, 100.0})
    void promotesWithoutAmountThreshold(double amount) {
        config = JSONUtil.parseObj(config).set("minimumAmount", 999999).toBean(PaymentSuccessSetting.class);
        paidOrder(order("one", amount));
        var promotion = new PaymentSuccessPromotionVO();
        when(settings.target(config, true)).thenReturn(promotion);
        var result = service.view(query("one", "ORDER"));
        assertThat(result.getAmount()).isEqualByComparingTo(BigDecimal.valueOf(amount));
        assertThat(result.getPromotion()).isSameAs(promotion);
    }

    /** 合并支付按本交易中的多店铺订单累计，最终只返回一个推广入口。 */
    @Test void combinesOnlyThisTradesOrders() {
        Trade trade = new Trade(); trade.setMemberId("buyer-1"); trade.setPayStatus("PAID");
        when(trades.getBySn("trade")).thenReturn(trade);
        when(orders.getByTradeSn("trade")).thenReturn(List.of(order("one",60), order("two",50)));
        paidDependencies();
        var promotion = new PaymentSuccessPromotionVO();
        when(settings.target(config,true)).thenReturn(promotion);
        var result=service.view(query("trade","TRADE"));
        assertThat(result.getAmount()).isEqualByComparingTo("110");
        assertThat(result.getPromotion()).isSameAs(promotion);
        verify(settings).target(config,true);
    }

    /** 合并交易的已取消未付款子订单不累计金额，也不能使已支付结果一直待确认。 */
    @Test void cancelledSiblingDoesNotKeepPaidTradePending() {
        Trade trade=new Trade();trade.setMemberId("buyer-1");trade.setPayStatus("PAID");
        Order cancelled=order("cancelled",99);cancelled.setPayStatus("CANCEL");cancelled.setOrderStatus("CANCELLED");
        when(trades.getBySn("trade")).thenReturn(trade);
        when(orders.getByTradeSn("trade")).thenReturn(List.of(order("one",99),cancelled));
        paidDependencies();
        var promotion = new PaymentSuccessPromotionVO();
        when(settings.target(config, true)).thenReturn(promotion);
        var result=service.view(query("trade","TRADE"));
        assertThat(result.getStatus()).isEqualTo("PAID");assertThat(result.getAmount()).isEqualByComparingTo("99");assertThat(result.getPromotion()).isSameAs(promotion);
    }

    /** 退款尚未回写订单项标记时，也必须排除正在申请的订单。 */
    @Test void excludesRefundApplicationFromPromotion() {
        paidOrder(order("one",128));
        AfterSale sale=new AfterSale(); sale.setOrderSn("one"); sale.setServiceStatus("APPLY");
        when(afterSales.selectList(any())).thenReturn(List.of(sale));
        assertThat(service.view(query("one","ORDER")).getPromotion()).isNull();
        verify(settings, never()).target(any(), anyBoolean());
    }

    /** 部分退款的订单整单退出推广，同时保留支付成功及历史实付。 */
    @Test void excludesPartiallyRefundedOrder() {
        paidOrder(order("one",128));
        OrderItem item=new OrderItem(); item.setOrderSn("one"); item.setGoodsId("bought"); item.setIsRefund("PART_REFUND"); item.setRefundPrice(java.math.BigDecimal.valueOf(1d));
        when(items.selectList(any())).thenReturn(List.of(item));
        var result=service.view(query("one","ORDER"));
        assertThat(result.getStatus()).isEqualTo("PAID");
        assertThat(result.getAmount()).isEqualByComparingTo("128");
        assertThat(result.getPromotion()).isNull();
        verify(settings, never()).target(any(), anyBoolean());
    }

    /** 已购排除按SPU处理，同一商品其他规格也不再重复推荐。 */
    @Test void excludesPurchasedSpuAcrossVariants() {
        paidOrder(order("one",99));
        OrderItem item=new OrderItem(); item.setGoodsId("spu-1"); item.setOrderSn("one");
        when(items.selectList(any())).thenReturn(List.of(item));
        service.view(query("one","ORDER"));
        verify(settings).recommend(config,Set.of("spu-1"));
    }

    /** 预约或特殊业务支付成功，仍不能获得普通商品订单推广资格。 */
    @Test void appointmentDoesNotQualify() {
        Order order=order("one",128); order.setOrderType("APPOINTMENT"); paidOrder(order);
        assertThat(service.view(query("one","ORDER")).getPromotion()).isNull();
        verify(settings, never()).target(any(), anyBoolean());
    }

    /** 活动开始前支付的订单及24小时前支付的订单不补发推广。 */
    @Test void excludesPaymentOutsideWindow() {
        Order order=order("one",128); order.setPaymentTime(new Date(System.currentTimeMillis()-Duration.ofHours(25).toMillis()));
        paidOrder(order);
        assertThat(service.view(query("one","ORDER")).getPromotion()).isNull();
        verify(settings, never()).target(any(), anyBoolean());
    }

    /** 推广结束时刻及之后不可展示，不使用客户端本地时间。 */
    @Test void endedPromotionIsHidden() {
        paidOrder(order("one",128));config.setEndTime(System.currentTimeMillis());
        assertThat(service.view(query("one","ORDER")).getPromotion()).isNull();
        verifyNoInteractions(afterSales);
    }

    /**
     * 所有支持的客户端满足同一套订单资格即可展示推广，不再按渠道过滤。
     * @param clientType H5、小程序或APP
     */
    @ParameterizedTest
    @ValueSource(strings = {"H5", "WECHAT_MP", "APP"})
    void promotesAcrossAllSupportedClients(String clientType) {
        paidOrder(order("one",128));
        var promotion = new PaymentSuccessPromotionVO();
        when(settings.target(config, true)).thenReturn(promotion);
        var query = query("one", "ORDER");
        query.setClientType(clientType);
        var result=service.view(query);
        assertThat(result.getStatus()).isEqualTo("PAID");
        assertThat(result.getPromotion()).isSameAs(promotion);
    }

    /** 推荐接口失败不能掩盖真实支付成功。 */
    @Test void recommendationFailureKeepsPaymentResult() {
        paidOrder(order("one",99));
        when(settings.recommend(any(),anySet())).thenThrow(new IllegalStateException("recommendation unavailable"));
        var result=service.view(query("one","ORDER"));
        assertThat(result.getStatus()).isEqualTo("PAID");assertThat(result.getGoods()).isEmpty();
    }

    /** 失效配置不能让真实支付结果也变为查询失败。 */
    @Test void brokenConfigurationKeepsPaymentResult() {
        when(orders.getBySn("one")).thenReturn(order("one",128));
        when(settings.read()).thenThrow(new IllegalArgumentException("bad historical config"));
        assertThat(service.view(query("one","ORDER")).getStatus()).isEqualTo("PAID");
    }

    /** 推荐依赖的订单项查询失败时，支付成功和金额仍可正常展示。 */
    @Test void itemQueryFailureKeepsPaymentResult() {
        when(orders.getBySn("one")).thenReturn(order("one",128));
        when(items.selectList(any())).thenThrow(new IllegalStateException("items unavailable"));
        var result=service.view(query("one","ORDER"));
        assertThat(result.getStatus()).isEqualTo("PAID");assertThat(result.getAmount()).isEqualByComparingTo("128");
        verifyNoInteractions(settings);
    }

    /** 充值成功仅返回本人充值记录，不进入商品推荐和推广。 */
    @Test void rechargeIsIsolated() {
        Recharge recharge=new Recharge();recharge.setMemberId("buyer-1");recharge.setPayStatus("PAID");recharge.setRechargeMoney(new java.math.BigDecimal("200"));
        when(recharges.selectOne(any())).thenReturn(recharge);
        var result=service.view(query("recharge","RECHARGE"));
        assertThat(result.getStatus()).isEqualTo("PAID");assertThat(result.getAmount()).isEqualByComparingTo("200");
        assertThat(result.getPromotion()).isNull();verifyNoInteractions(settings);
    }

    /** 构建当前买家的普通已付款订单。 */
    private Order order(String sn,double amount){Order order=new Order();order.setSn(sn);order.setMemberId("buyer-1");order.setOrderStatus("UNDELIVERED");order.setPayStatus("PAID");order.setOrderType("NORMAL");order.setOrderPromotionType("NORMAL");order.setFlowPrice(java.math.BigDecimal.valueOf(amount));order.setPaymentTime(new Date());order.setPaymentMethod("WECHAT");return order;}
    /** 准备单订单查询。 */
    private void paidOrder(Order order){when(orders.getBySn(order.getSn())).thenReturn(order);paidDependencies();}
    /** 准备支付成功后的配置与空订单项，按需覆盖真实边界数据。 */
    private void paidDependencies(){when(settings.read()).thenReturn(config);}
    /** 构建成功页请求，不提供任何客户端金额。 */
    private PaymentSuccessQuery query(String sn,String type){PaymentSuccessQuery query=new PaymentSuccessQuery();query.setSn(sn);query.setOrderType(type);query.setClientType("H5");return query;}
}
