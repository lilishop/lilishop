package cn.lili.modules.payment.kit.plugin.wechat;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.modules.payment.service.RefundLogService;
import cn.lili.modules.system.entity.dto.payment.WechatPaymentSetting;
import com.wechat.pay.java.core.Config;
import com.wechat.pay.java.service.refund.RefundService;
import com.wechat.pay.java.service.refund.model.CreateRequest;
import com.wechat.pay.java.service.refund.model.Refund;
import com.wechat.pay.java.service.refund.model.Status;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 微信退款十进制元分转换、支付金额补取及溢出阻断回归，渠道请求完全模拟。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class WechatRefundDecimalTest {

    /** 渠道请求沿用HALF_UP到分，退款及支付金额均不经过Double。 */
    @Test
    void preservesRefundRoundingAndExactLargePaymentTotal() {
        RefundLogService logs = mock(RefundLogService.class);
        OrderService orders = mock(OrderService.class);
        WechatConfigSupport configs = mock(WechatConfigSupport.class);
        WechatRefundSupport support = new WechatRefundSupport(logs, orders, configs);
        WechatPaymentSetting setting = new WechatPaymentSetting();
        Config config = mock(Config.class);
        when(configs.getPaymentSetting()).thenReturn(setting);
        when(configs.getWechatConfig(setting)).thenReturn(config);
        RefundService channel = mock(RefundService.class);
        Refund result = new Refund();
        result.setRefundId("refund");
        result.setStatus(Status.SUCCESS);
        when(channel.create(any())).thenReturn(result);
        RefundLog log = new RefundLog();
        log.setOrderSn("order");
        log.setTotalAmount(new BigDecimal("0.005"));
        log.setPayPrice(new BigDecimal("10.005"));
        try (var builders = mockConstruction(RefundService.Builder.class, (builder, context) -> {
            when(builder.config(any())).thenReturn(builder);
            when(builder.build()).thenReturn(channel);
        })) {
            support.refund(log, "https://example.invalid/refund");
            log.setTotalAmount(new BigDecimal("0.29"));
            log.setPayPrice(null);
            when(orders.getPaymentTotal("order")).thenReturn(new BigDecimal("90071992547409.91"));
            support.refund(log, "https://example.invalid/refund");
        }
        ArgumentCaptor<CreateRequest> requests = ArgumentCaptor.forClass(CreateRequest.class);
        verify(channel, times(2)).create(requests.capture());
        assertThat(requests.getAllValues().get(0).getAmount().getRefund()).isEqualTo(1L);
        assertThat(requests.getAllValues().get(0).getAmount().getTotal()).isEqualTo(1001L);
        assertThat(requests.getAllValues().get(1).getAmount().getRefund()).isEqualTo(29L);
        assertThat(requests.getAllValues().get(1).getAmount().getTotal()).isEqualTo(9007199254740991L);
        assertThat(log.getIsRefund()).isTrue();
    }

    /** 超出long整数分范围时在调用渠道前失败，不写入成功退款日志。 */
    @Test
    void blocksOverflowBeforeRequestingChannelRefund() {
        RefundLogService logs = mock(RefundLogService.class);
        OrderService orders = mock(OrderService.class);
        WechatConfigSupport configs = mock(WechatConfigSupport.class);
        RefundLog log = new RefundLog();
        log.setTotalAmount(new BigDecimal("92233720368547758.08"));
        log.setPayPrice(BigDecimal.ONE);
        assertThatThrownBy(() -> new WechatRefundSupport(logs, orders, configs).refund(log, "unused"))
                .isInstanceOf(ServiceException.class);
        verifyNoInteractions(configs, orders, logs);
    }
}
