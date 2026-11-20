package cn.lili.modules.payment.kit.plugin.alipay;

import cn.hutool.json.JSONUtil;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import com.alipay.api.internal.util.AlipaySignature;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.context.request.RequestContextHolder;
import org.springframework.web.context.request.ServletRequestAttributes;

import java.util.HashMap;
import java.util.Map;

import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 支付宝同步返回回归，应用定位参数不得污染签名，未验签成功不得进入成功页。
 * 不模拟支付入账，订单是否已支付仍由成功页服务端接口确认。
 *
 * @author Bulbasaur
 * @since 2026-11-19
 */
class AliPaySuccessReturnTest {
    /** 同步验签成功且上下文合法时进入成功页，并保留支付宝原始签名字段。 */
    @Test void validReturnKeepsSignedParametersAndPaymentContext() throws Exception {
        assertThat(callback(true,"SN-1","ORDER")).isEqualTo("https://shop.example/pages/cart/payment/success?paymentMethod=ALIPAY&sn=SN-1&orderType=ORDER");
    }

    /** 验签失败只能前往订单查询，不能显示客户端宣称的支付成功。 */
    @Test void invalidSignatureDoesNotEnterSuccessPage() throws Exception {
        assertThat(callback(false,"SN-1","ORDER")).isEqualTo("https://shop.example/pages/order/myOrder?status=0");
    }

    /** 非白名单业务类型不能通过同步返回拼接任意跳转。 */
    @Test void unknownContextDoesNotEnterSuccessPage() throws Exception {
        assertThat(callback(true,"SN-1","EXTERNAL")).isEqualTo("https://shop.example/pages/order/myOrder?status=0");
    }

    /**
     * 执行本地同步返回，不读取证书、不请求支付宝也不写业务数据。
     * @param verified 模拟验签结果
     * @param sn 支付定位编号
     * @param type 支付业务类型
     * @return 最终重定向地址
     * @throws Exception 模拟SDK签名调用异常
     */
    private String callback(boolean verified,String sn,String type) throws Exception {
        SettingService settings=mock(SettingService.class);
        Setting alipay=new Setting();alipay.setSettingValue(JSONUtil.toJsonStr(Map.of("alipayPublicCertPath","test-cert")));
        Setting connect=new Setting();connect.setSettingValue(JSONUtil.toJsonStr(Map.of("wap","https://shop.example")));
        when(settings.get(SettingEnum.ALIPAY_PAYMENT.name())).thenReturn(alipay);
        when(settings.get(SettingEnum.CONNECT_SETTING.name())).thenReturn(connect);
        AliPayPlugin plugin=new AliPayPlugin();ReflectionTestUtils.setField(plugin,"settingService",settings);
        MockHttpServletRequest request=new MockHttpServletRequest();request.setParameter("paymentSn",sn);request.setParameter("contextType",type);
        MockHttpServletResponse response=new MockHttpServletResponse();
        Map<String,String> parameters=new HashMap<>(Map.of("paymentSn",sn,"contextType",type,"out_trade_no","signed-order","sign","signed-value"));
        RequestContextHolder.setRequestAttributes(new ServletRequestAttributes(request,response));
        try(var api=mockStatic(AliPayApi.class);var signature=mockStatic(AlipaySignature.class)){
            api.when(()->AliPayApi.toMap(request)).thenReturn(parameters);
            signature.when(()->AlipaySignature.rsaCertCheckV1(anyMap(),eq("test-cert"),eq("UTF-8"),eq("RSA2"))).thenAnswer(invocation->{
                Map<String,String> signed=invocation.getArgument(0);
                assertThat(signed).doesNotContainKeys("paymentSn","contextType","paidMemberSn");
                assertThat(signed).containsEntry("out_trade_no","signed-order").containsEntry("sign","signed-value");
                return verified;
            });
            plugin.callBack(request);
            signature.verify(()->AlipaySignature.rsaCertCheckV1(anyMap(),eq("test-cert"),eq("UTF-8"),eq("RSA2")));
            return response.getRedirectedUrl();
        }finally{RequestContextHolder.resetRequestAttributes();}
    }
}
