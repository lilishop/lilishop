package cn.lili.modules.payment.kit;

import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ClientTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.StoreFlowService;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.modules.payment.entity.enums.CashierEnum;
import cn.lili.modules.payment.entity.enums.PaymentClientEnum;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.payment.kit.dto.PayParam;
import cn.lili.modules.payment.kit.params.CashierExecute;
import cn.lili.modules.promotion.service.GiftCardCashService;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.payment.PaymentSupportSetting;
import cn.lili.modules.system.entity.dto.payment.dto.PaymentSupportItem;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dto.TransferResultDTO;
import cn.lili.modules.wallet.service.MemberWalletService;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 支付插件 SPI 注册中心与全链路路由单元测试。
 * 验证内置渠道兼容映射以及第三方支付渠道（如 STRIPE）无需修改 PaymentMethodEnum 即可完成支付、回调、退款与打款。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class PaymentPluginRegistryTest {

    /**
     * 验证内置插件按 Bean 名自动映射渠道编码与中文名称，未知渠道抛出 PAY_NOT_SUPPORT。
     */
    @Test
    void registryShouldMapBuiltInBeansAndRejectUnknownCode() {
        Payment wechat = mock(Payment.class);
        Payment alipay = mock(Payment.class);
        Map<String, Payment> beans = new LinkedHashMap<>();
        beans.put("wechatPlugin", wechat);
        beans.put("aliPayPlugin", alipay);

        PaymentPluginRegistry registry = new PaymentPluginRegistry(beans);

        assertSame(wechat, registry.require(PaymentMethodEnum.WECHAT));
        assertSame(wechat, registry.require("wechat"));
        assertSame(alipay, registry.require("aliPayPlugin"));
        assertEquals("微信", registry.registeredDisplayNames().get("WECHAT"));
        assertEquals("支付宝", registry.registeredDisplayNames().get("ALIPAY"));

        ServiceException ex = assertThrows(ServiceException.class, () -> registry.require("NON_EXISTENT"));
        assertEquals(ResultCode.PAY_NOT_SUPPORT, ex.getResultCode());
    }

    /**
     * 验证自定义第三方支付插件（STRIPE）零改动接入收银台支付、异步通知、售后退款与打款全链路。
     */
    @Test
    void customSpiPaymentPluginShouldRouteThroughCashierRefundAndTransferWithoutEnumChange() {
        AtomicBoolean h5Called = new AtomicBoolean(false);
        AtomicBoolean notifyCalled = new AtomicBoolean(false);
        AtomicBoolean refundCalled = new AtomicBoolean(false);
        AtomicBoolean transferCalled = new AtomicBoolean(false);

        Payment stripePlugin = new Payment() {
            @Override
            public String paymentCode() {
                return "stripe";
            }

            @Override
            public String paymentDisplayName() {
                return "Stripe";
            }

            @Override
            public ResultMessage<Object> h5pay(HttpServletRequest request, HttpServletResponse response, PayParam payParam) {
                h5Called.set(true);
                ResultMessage<Object> msg = new ResultMessage<>();
                msg.setSuccess(true);
                msg.setResult("https://checkout.stripe.test/session");
                return msg;
            }

            @Override
            public void notify(HttpServletRequest request, HttpServletResponse response) {
                notifyCalled.set(true);
            }

            @Override
            public void refund(RefundLog refundLog) {
                refundCalled.set(true);
            }

            @Override
            public TransferResultDTO transfer(MemberWithdrawApply memberWithdrawApply) {
                transferCalled.set(true);
                return TransferResultDTO.builder().result(true).build();
            }
        };

        PaymentPluginRegistry registry = new PaymentPluginRegistry(Map.of("stripePaymentBean", stripePlugin));
        assertTrue(registry.registeredCodes().contains("STRIPE"));
        assertEquals("Stripe", registry.registeredDisplayNames().get("STRIPE"));
        assertEquals("https://api.example.com/buyer/payment/cashier/notify/STRIPE",
                stripePlugin.notifyUrl("https://api.example.com", "STRIPE"));

        // 1. 收银台支付 + 异步通知
        SettingService settingService = mock(SettingService.class);
        PaymentSupportSetting supportSetting = new PaymentSupportSetting();
        PaymentSupportItem h5Support = new PaymentSupportItem();
        h5Support.setClient(ClientTypeEnum.H5.name());
        h5Support.setSupports(List.of("WECHAT", "STRIPE"));
        supportSetting.setPaymentSupportItems(List.of(h5Support));
        Setting setting = new Setting();
        setting.setSettingValue(JSONUtil.toJsonStr(supportSetting));
        when(settingService.get(SettingEnum.PAYMENT_SUPPORT.name())).thenReturn(setting);

        PaymentTransferSupport transferSupport = new PaymentTransferSupport(registry);
        CashierSupport cashierSupport = new CashierSupport(
                transferSupport,
                registry,
                List.of(mock(CashierExecute.class)),
                mock(MemberWalletService.class),
                settingService
        );

        PayParam payParam = new PayParam();
        payParam.setClientType(ClientTypeEnum.H5.name());
        payParam.setOrderType(CashierEnum.ORDER.name());
        payParam.setSn("O20261205001");

        ResultMessage<Object> result = cashierSupport.payment(
                "stripe", PaymentClientEnum.H5, mock(HttpServletRequest.class), mock(HttpServletResponse.class), payParam);
        assertTrue(h5Called.get());
        assertEquals("https://checkout.stripe.test/session", result.getResult());

        cashierSupport.notify("STRIPE", mock(HttpServletRequest.class), mock(HttpServletResponse.class));
        assertTrue(notifyCalled.get());

        // 2. 提现打款
        TransferResultDTO transferResult = cashierSupport.transfer("STRIPE", new MemberWithdrawApply());
        assertTrue(transferCalled.get());
        assertTrue(transferResult.getResult());

        // 3. 售后退款
        StoreFlowService storeFlowService = mock(StoreFlowService.class);
        OrderService orderService = mock(OrderService.class);
        GiftCardCashService giftCardCashService = mock(GiftCardCashService.class);
        Order order = new Order();
        order.setSn("O20261205001");
        order.setPaymentMethod("STRIPE");
        order.setReceivableNo("pi_test_123");
        when(orderService.getBySn("O20261205001")).thenReturn(order);
        AfterSale afterSale = new AfterSale();
        afterSale.setSn("AF20261205001");
        afterSale.setOrderSn("O20261205001");
        afterSale.setMemberId("M1");
        when(giftCardCashService.resolveChannelRefundAfterGiftCardForAfterSale(afterSale)).thenReturn(new BigDecimal("19.90"));

        RefundSupport refundSupport = new RefundSupport(storeFlowService, orderService, giftCardCashService, registry);
        refundSupport.refund(afterSale);
        assertTrue(refundCalled.get());
        verify(storeFlowService).refundOrder(afterSale);
    }
}
