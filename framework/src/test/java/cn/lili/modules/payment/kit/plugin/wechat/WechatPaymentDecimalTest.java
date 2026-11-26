package cn.lili.modules.payment.kit.plugin.wechat;

import cn.lili.modules.payment.kit.CashierSupport;
import cn.lili.modules.payment.kit.dto.PayParam;
import cn.lili.modules.payment.kit.dto.PaymentSuccessParams;
import cn.lili.modules.payment.kit.params.dto.CashierParam;
import cn.lili.modules.payment.service.PaymentService;
import cn.lili.modules.system.entity.dto.payment.WechatPaymentSetting;
import com.wechat.pay.java.core.Config;
import com.wechat.pay.java.core.notification.NotificationParser;
import com.wechat.pay.java.core.notification.RequestParam;
import com.wechat.pay.java.service.payments.model.Transaction;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;
import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.*;

/**
 * 微信支付整数分范围、分以下金额拒绝及已验签通知的十进制金额回归，不连接支付渠道。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class WechatPaymentDecimalTest {
    private final WechatPlugin plugin = new WechatPlugin();
    private final CashierSupport cashier = mock(CashierSupport.class);
    private final WechatConfigSupport configs = mock(WechatConfigSupport.class);
    private final WechatPaymentSetting setting = new WechatPaymentSetting();

    /** 注入模拟配置及收银台，任何测试均不加载真实商户配置或发送网络请求。 */
    @BeforeEach
    void setUp() {
        ReflectionTestUtils.setField(plugin, "cashierSupport", cashier);
        ReflectionTestUtils.setField(plugin, "wechatConfigSupport", configs);
        when(configs.getPaymentSetting()).thenReturn(setting);
        when(configs.getWechatConfig(setting)).thenReturn(mock(Config.class));
    }

    /** 29分和微信Integer最大分值均精确写入预下单上下文。 */
    @Test
    void convertsCentsExactlyIncludingIntegerLimit() {
        assertThat(prepayFen("0.29")).isEqualTo(29);
        assertThat(prepayFen("21474836.47")).isEqualTo(Integer.MAX_VALUE);
    }

    /** 分以下余数或超过微信整数分范围时，禁止截断或溢出后继续构造预下单。 */
    @Test
    void rejectsFractionalCentsAndIntegerOverflow() {
        assertThatThrownBy(() -> prepayFen("0.001")).isInstanceOf(ArithmeticException.class);
        assertThatThrownBy(() -> prepayFen("21474836.48")).isInstanceOf(ArithmeticException.class);
        verify(configs, never()).getWechatConfig(any());
    }

    /** 在验签解析边界模拟成功交易，验证原始整数分直达业务通知，不经过Double。 */
    @Test
    void forwardsVerifiedTransactionAmountAsDecimal() throws Exception {
        PaymentService payments = mock(PaymentService.class);
        ReflectionTestUtils.setField(plugin, "paymentService", payments);
        setting.setMchId("merchant");
        setting.setJsapiAppId("app");
        Transaction transaction = mock(Transaction.class, RETURNS_DEEP_STUBS);
        when(transaction.getMchid()).thenReturn("merchant");
        when(transaction.getAppid()).thenReturn("app");
        when(transaction.getTradeState()).thenReturn(Transaction.TradeStateEnum.SUCCESS);
        when(transaction.getTransactionId()).thenReturn("receipt");
        when(transaction.getAmount().getTotal()).thenReturn(Integer.MAX_VALUE);
        when(transaction.getAttach()).thenReturn(URLEncoder.encode("{\"orderType\":\"ORDER\",\"sn\":\"order\"}", StandardCharsets.UTF_8));
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.addHeader("Wechatpay-Serial", "serial");
        request.addHeader("Wechatpay-Nonce", "nonce");
        request.addHeader("Wechatpay-Signature", "signature");
        request.addHeader("Wechatpay-Timestamp", "1");
        request.setContent("{}".getBytes(StandardCharsets.UTF_8));
        try (var parsers = mockConstruction(NotificationParser.class,
                (parser, context) -> when(parser.parse(any(RequestParam.class), eq(Transaction.class))).thenReturn(transaction))) {
            plugin.verifyNotify(request);
        }
        ArgumentCaptor<PaymentSuccessParams> params = ArgumentCaptor.forClass(PaymentSuccessParams.class);
        verify(payments).success(params.capture());
        assertThat(params.getValue().getPrice()).isEqualByComparingTo("21474836.47");
        assertThat(params.getValue().getPayParam().getSn()).isEqualTo("order");
    }

    /**
     * 使用真实预下单准备方法读取待发送整数分，不执行渠道下单。
     * @param amount 服务端应付金额，单位元
     * @return 预下单整数分
     */
    private Integer prepayFen(String amount) {
        CashierParam param = new CashierParam();
        param.setPrice(new BigDecimal(amount));
        when(cashier.cashierParam(any())).thenReturn(param);
        Object context = ReflectionTestUtils.invokeMethod(plugin, "buildPrepayContext", new PayParam());
        return (Integer) ReflectionTestUtils.getField(context, "fen");
    }
}
