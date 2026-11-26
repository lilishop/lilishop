package cn.lili.modules.payment.kit.plugin.alipay;

import cn.lili.modules.payment.kit.dto.PaymentSuccessParams;
import cn.lili.modules.payment.service.PaymentService;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.service.SettingService;
import com.alipay.api.domain.AlipayTradeQueryModel;
import com.alipay.api.internal.util.AlipaySignature;
import com.alipay.api.response.AlipayTradeQueryResponse;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 支付宝通知与查单金额直接读取十进制字符串，模拟渠道验签及响应，不发送真实请求。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class AliPayPaymentDecimalTest {

    /** 高精度样本在已验签通知中保持分位，并确认未验签通知不能触发入账。 */
    @Test
    void forwardsExactSignedAmountAndRejectsUnverifiedNotification() throws Exception {
        AliPayPlugin plugin = new AliPayPlugin();
        PaymentService payments = mock(PaymentService.class);
        SettingService settings = mock(SettingService.class);
        Setting setting = new Setting();
        setting.setSettingValue("{\"appId\":\"app\",\"alipayPublicCertPath\":\"test-cert\"}");
        when(settings.get(any())).thenReturn(setting);
        ReflectionTestUtils.setField(plugin, "settingService", settings);
        ReflectionTestUtils.setField(plugin, "paymentService", payments);
        MockHttpServletRequest request = new MockHttpServletRequest();
        Map<String, String> notice = Map.of("app_id", "app", "trade_status", "TRADE_SUCCESS",
                "trade_no", "receipt", "total_amount", "90071992547409.91",
                "passback_params", "orderType=ORDER&sn=order");
        try (var api = mockStatic(AliPayApi.class); var signatures = mockStatic(AlipaySignature.class)) {
            api.when(() -> AliPayApi.toMap(request)).thenReturn(notice);
            signatures.when(() -> AlipaySignature.rsaCertCheckV1(notice, "test-cert", "UTF-8", "RSA2")).thenReturn(false);
            assertThat(plugin.verifyNotify(request)).isFalse();
            verifyNoInteractions(payments);
            signatures.when(() -> AlipaySignature.rsaCertCheckV1(notice, "test-cert", "UTF-8", "RSA2")).thenReturn(true);
            assertThat(plugin.verifyNotify(request)).isTrue();
        }
        ArgumentCaptor<PaymentSuccessParams> params = ArgumentCaptor.forClass(PaymentSuccessParams.class);
        verify(payments).success(params.capture());
        assertThat(params.getValue().getPrice()).isEqualByComparingTo("90071992547409.91");
        assertThat(params.getValue().getPayParam().getSn()).isEqualTo("order");
    }

    /** 查单读取精确十进制，历史非法金额仍按原约定返回null，不将其改成零。 */
    @Test
    void readsExactQueryAmountAndPreservesInvalidAmountFallback() {
        AliPayPlugin plugin = new AliPayPlugin();
        AlipayTradeQueryResponse response = new AlipayTradeQueryResponse();
        response.setCode("10000");
        response.setTradeStatus("TRADE_SUCCESS");
        response.setTotalAmount("90071992547409.91");
        try (var api = mockStatic(AliPayApi.class)) {
            api.when(() -> AliPayApi.tradeQueryToResponse(any(AlipayTradeQueryModel.class))).thenReturn(response);
            assertThat(plugin.query("payment").getTotalAmount()).isEqualByComparingTo("90071992547409.91");
            response.setTotalAmount("bad-amount");
            assertThat(plugin.query("payment").getTotalAmount()).isNull();
        }
    }
}
