package cn.lili.controller.payment;

import cn.lili.modules.payment.entity.dto.PaymentSuccessQuery;
import cn.lili.modules.payment.entity.vo.PaymentSuccessViewVO;
import cn.lili.modules.payment.service.PaymentSuccessPageService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import org.springframework.validation.beanvalidation.LocalValidatorFactoryBean;
import org.junit.jupiter.api.AfterEach;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.*;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.*;

/**
 * 支付成功页 HTTP 参数绑定回归，验证非法上下文被拒绝，客户端无法提交金额或支付状态。
 * 使用真实 MVC 与 Bean Validation，支付服务为替身，不代表支付渠道或鉴权集成验收。
 *
 * @author Bulbasaur
 * @since 2026-11-19
 */
class PaymentSuccessPageControllerTest {
    private final PaymentSuccessPageService service = mock(PaymentSuccessPageService.class);
    private final LocalValidatorFactoryBean validator = new LocalValidatorFactoryBean();
    private MockMvc mvc;

    /** 初始化真实参数校验器与独立 MVC，不启动数据库或外部支付服务。 */
    @BeforeEach
    void setup() {
        validator.afterPropertiesSet();
        mvc = MockMvcBuilders.standaloneSetup(new PaymentSuccessPageController(service))
                .setValidator(validator).build();
    }

    /** 释放校验器资源。 */
    @AfterEach
    void cleanup() {
        validator.close();
    }

    /**
     * 单订单、合并交易及充值均传递到服务层，由服务端核验业务归属。
     * @param type 允许的支付上下文类型
     * @throws Exception HTTP 模拟请求失败
     */
    @ParameterizedTest
    @ValueSource(strings = {"ORDER", "TRADE", "RECHARGE"})
    void bindsSupportedContexts(String type) throws Exception {
        when(service.view(any())).thenReturn(new PaymentSuccessViewVO());
        mvc.perform(get("/buyer/payment/success-page")
                        .param("sn", "SN-1001").param("orderType", type).param("clientType", "H5"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.result.status").value("PENDING"));
        verify(service).view(argThat(query -> "SN-1001".equals(query.getSn())
                && type.equals(query.getOrderType()) && "H5".equals(query.getClientType())));
    }

    /**
     * 缺少或超长编号、非白名单类型及客户端必须在调用支付服务前拒绝。
     * @throws Exception HTTP 模拟请求失败
     */
    @Test
    void rejectsInvalidContextBeforeCallingService() throws Exception {
        String[][] invalid = {{"", "ORDER", "H5"}, {"X".repeat(65), "ORDER", "H5"},
                {"SN-1", "OTHER", "H5"}, {"SN-1", "ORDER", "PC"}, {"SN-1", "ORDER", ""}};
        for (String[] query : invalid) {
            mvc.perform(get("/buyer/payment/success-page").param("sn", query[0])
                            .param("orderType", query[1]).param("clientType", query[2]))
                    .andExpect(status().isBadRequest());
        }
        verifyNoInteractions(service);
    }

    /**
     * 伪造成功及金额参数不能改变服务端待确认结果，返回时也不回显这些参数。
     * @throws Exception HTTP 模拟请求失败
     */
    @Test
    void ignoresForgedSuccessAndAmount() throws Exception {
        when(service.view(any(PaymentSuccessQuery.class))).thenReturn(new PaymentSuccessViewVO());
        mvc.perform(get("/buyer/payment/success-page").param("sn", "SN-1001")
                        .param("orderType", "ORDER").param("clientType", "WECHAT_MP")
                        .param("status", "PAID").param("amount", "99999.99"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.result.status").value("PENDING"))
                .andExpect(jsonPath("$.result.amount").value(0))
                .andExpect(jsonPath("$.result.goods").isEmpty())
                .andExpect(jsonPath("$.result.promotion").doesNotExist());
    }
}
