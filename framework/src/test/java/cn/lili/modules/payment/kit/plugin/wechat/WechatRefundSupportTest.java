package cn.lili.modules.payment.kit.plugin.wechat;

import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.modules.payment.service.RefundLogService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.wechat.pay.java.service.refund.model.RefundNotification;
import com.wechat.pay.java.service.refund.model.Status;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 微信支付退款异步通知状态推进单元测试
 * 验证 {@link RefundNotification} 的 refundStatus 判定、清空历史错误文案以及已成功退款的幂等保护。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@ExtendWith(MockitoExtension.class)
class WechatRefundSupportTest {

    @Mock
    private RefundLogService refundLogService;

    @Mock
    private OrderService orderService;

    @Mock
    private WechatConfigSupport wechatConfigSupport;

    private WechatRefundSupport wechatRefundSupport;

    @BeforeEach
    void setUp() {
        wechatRefundSupport = new WechatRefundSupport(refundLogService, orderService, wechatConfigSupport);
    }

    @Test
    void applyRefundNotification_marksRefundSuccessAndClearsErrorMessage() {
        RefundLog refundLog = RefundLog.builder()
                .outOrderNo("OC2126119566077100032")
                .paymentReceivableNo("4500000580202611272395041749")
                .isRefund(false)
                .errorMessage("微信退款异步通知非成功状态: null")
                .build();
        when(refundLogService.getOne(any(Wrapper.class))).thenReturn(refundLog);

        RefundNotification notification = new RefundNotification();
        notification.setOutRefundNo("OC2126119566077100032");
        notification.setRefundId("50302909422026112781471663476");
        notification.setTransactionId("4500000580202611272395041749");
        notification.setRefundStatus(Status.SUCCESS);

        wechatRefundSupport.applyRefundNotification(notification);

        assertTrue(Boolean.TRUE.equals(refundLog.getIsRefund()));
        assertEquals("50302909422026112781471663476", refundLog.getReceivableNo());
        assertNull(refundLog.getErrorMessage());
        verify(refundLogService).saveOrUpdate(refundLog);
    }

    @Test
    void applyRefundNotification_doesNotDowngradeAlreadySucceededRefund() {
        RefundLog refundLog = RefundLog.builder()
                .outOrderNo("OC2126119566077100032")
                .isRefund(true)
                .receivableNo("50302909422026112781471663476")
                .build();
        when(refundLogService.getOne(any(Wrapper.class))).thenReturn(refundLog);

        RefundNotification notification = new RefundNotification();
        notification.setOutRefundNo("OC2126119566077100032");
        notification.setRefundStatus(Status.ABNORMAL);

        wechatRefundSupport.applyRefundNotification(notification);

        assertTrue(Boolean.TRUE.equals(refundLog.getIsRefund()));
        assertNull(refundLog.getErrorMessage());
        verify(refundLogService, never()).saveOrUpdate(any());
    }

    @Test
    void applyRefundNotification_recordsErrorWhenStatusIsAbnormal() {
        RefundLog refundLog = RefundLog.builder()
                .outOrderNo("OC2126119566077100032")
                .isRefund(false)
                .build();
        when(refundLogService.getOne(any(Wrapper.class))).thenReturn(refundLog);

        RefundNotification notification = new RefundNotification();
        notification.setOutRefundNo("OC2126119566077100032");
        notification.setRefundStatus(Status.ABNORMAL);

        wechatRefundSupport.applyRefundNotification(notification);

        assertFalse(Boolean.TRUE.equals(refundLog.getIsRefund()));
        assertEquals("微信退款异步通知非成功状态: ABNORMAL", refundLog.getErrorMessage());
        verify(refundLogService).saveOrUpdate(refundLog);
    }
}
