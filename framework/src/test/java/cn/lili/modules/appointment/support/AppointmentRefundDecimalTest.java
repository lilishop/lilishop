package cn.lili.modules.appointment.support;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.appointment.entity.dos.AppointmentOrderExt;
import cn.lili.modules.appointment.entity.dos.AppointmentWorkOrder;
import cn.lili.modules.appointment.entity.dto.AppointmentNoShowRefundDTO;
import cn.lili.modules.appointment.entity.dto.AppointmentPlatformRefundDTO;
import cn.lili.modules.appointment.mapper.AppointmentOrderExtMapper;
import cn.lili.modules.appointment.mapper.AppointmentVerificationCodeMapper;
import cn.lili.modules.appointment.mapper.AppointmentWorkOrderMapper;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.support.OrderLifecycleSupport;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 预约服务退款高精度金额与边界校验测试
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class AppointmentRefundDecimalTest {

    private AppointmentAfterSaleSupport support;
    private AppointmentWorkOrderMapper workOrders;
    private AppointmentOrderExtMapper extensions;
    private OrderMapper orders;
    private OrderItemService orderItems;
    private AppointmentSlotStockSupport slots;
    private AppointmentVerificationSupport verification;
    private AppointmentVerificationCodeMapper verificationCodes;

    @BeforeEach
    void setUp() {
        workOrders = mock(AppointmentWorkOrderMapper.class);
        extensions = mock(AppointmentOrderExtMapper.class);
        orders = mock(OrderMapper.class);
        orderItems = mock(OrderItemService.class);
        slots = mock(AppointmentSlotStockSupport.class);
        verification = mock(AppointmentVerificationSupport.class);
        verificationCodes = mock(AppointmentVerificationCodeMapper.class);
        support = new AppointmentAfterSaleSupport(workOrders, verificationCodes,
                extensions, orders, mock(OrderLifecycleSupport.class), orderItems,
                mock(AppointmentNoticeSupport.class), slots, verification, mock(AppointmentConfigSupport.class));
    }

    /**
     * 验证剩余可退金额十进制精确计算
     */
    @Test
    @DisplayName("预约订单剩余可退金额精确计算")
    void testRemainingRefundableAmount() {
        Order order = new Order();
        order.setSn("APPT_001");
        order.setFlowPrice(new BigDecimal("88.88"));
        when(orders.selectOne(any(Wrapper.class))).thenReturn(order);

        AppointmentOrderExt ext = new AppointmentOrderExt();
        ext.setRefundedAmount(new BigDecimal("28.88"));
        when(extensions.selectOne(any(Wrapper.class))).thenReturn(ext);

        BigDecimal remaining = support.getRemainingRefundableAmount("APPT_001");
        assertThat(remaining).isEqualByComparingTo("60.00");

        // 未退过款场景
        ext.setRefundedAmount(null);
        assertThat(support.getRemainingRefundableAmount("APPT_001")).isEqualByComparingTo("88.88");
    }

    /**
     * 验证买家售后金额合法性校验边界
     */
    @Test
    @DisplayName("买家申请退款金额有效性校验（零额、超额与正好全退）")
    void testValidateBuyerAfterSaleAmount() {
        Order order = new Order();
        order.setSn("APPT_002");
        order.setOrderType(OrderTypeEnum.APPOINTMENT.name());
        order.setOrderStatus(OrderStatusEnum.PAID.name());
        order.setPayStatus(PayStatusEnum.PAID.name());
        order.setFlowPrice(new BigDecimal("100.00"));
        when(orders.selectOne(any(Wrapper.class))).thenReturn(order);

        AppointmentOrderExt ext = new AppointmentOrderExt();
        ext.setRefundedAmount(new BigDecimal("60.00"));
        when(extensions.selectOne(any(Wrapper.class))).thenReturn(ext);
        when(verificationCodes.selectCount(any(Wrapper.class))).thenReturn(1L);

        // 剩余 40.00，申请 40.00 允许
        support.validateBuyerAfterSaleAmount("APPT_002", new BigDecimal("40.00"));

        // 申请 40.01 超额拒绝
        assertThatThrownBy(() -> support.validateBuyerAfterSaleAmount("APPT_002", new BigDecimal("40.01")))
                .isInstanceOf(ServiceException.class);

        // 申请 0 或负数拒绝
        assertThatThrownBy(() -> support.validateBuyerAfterSaleAmount("APPT_002", BigDecimal.ZERO))
                .isInstanceOf(ServiceException.class);
        assertThatThrownBy(() -> support.validateBuyerAfterSaleAmount("APPT_002", new BigDecimal("-1.00")))
                .isInstanceOf(ServiceException.class);
    }

    /**
     * 验证平台退款与爽约退款参数对象的高精度金额模型
     */
    @Test
    @DisplayName("平台退款与爽约退款DTO高精度金额模型")
    void testPlatformAndNoShowRefundDto() {
        AppointmentPlatformRefundDTO platformDTO = new AppointmentPlatformRefundDTO();
        platformDTO.setRefundType("UNSERVED");
        platformDTO.setRefundAmount(new BigDecimal("75.50"));
        platformDTO.setReason("平台协商一致退款");
        assertThat(platformDTO.getRefundAmount()).isEqualByComparingTo("75.50");

        AppointmentNoShowRefundDTO noShowDTO = new AppointmentNoShowRefundDTO();
        noShowDTO.setRefundAmount(new BigDecimal("30.25"));
        noShowDTO.setReason("客户未到店爽约退款");
        assertThat(noShowDTO.getRefundAmount()).isEqualByComparingTo("30.25");
    }
}
