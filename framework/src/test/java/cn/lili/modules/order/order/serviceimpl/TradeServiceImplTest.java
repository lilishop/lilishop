package cn.lili.modules.order.order.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.order.service.OrderService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 交易服务支付协调回归测试，覆盖金额核验、分订单入账和失败传播，不连接数据库或支付渠道。
 *
 * @author Bulbasaur
 * @since 2026-11-13
 */
class TradeServiceImplTest {
    private final cn.lili.modules.order.order.mapper.TradeMapper tradeMapper = mock(cn.lili.modules.order.order.mapper.TradeMapper.class);
    private final OrderService orders = mock(OrderService.class);
    private final TradeServiceImpl service = new TradeServiceImpl(tradeMapper, null, null, orders, null, null, null, null, null, null, null, null);
    private final Trade trade = new Trade();

    /** 准备应付100元的交易及订单服务依赖，交易保存使用模拟对象验证调用。 */
    @BeforeEach
    void setUp() {
        trade.setSn("trade");
        trade.setFlowPrice(java.math.BigDecimal.valueOf(100D));
        trade.setPayStatus(PayStatusEnum.UNPAID.name());
        when(tradeMapper.selectOne(any())).thenReturn(trade);
        when(tradeMapper.updateById(any(Trade.class))).thenReturn(1);
    }

    /** 验证交易不存在时拒绝支付，禁止继续查询或更新订单。 */
    @Test
    void missingTradeDoesNotAttemptOrderPayment() {
        when(tradeMapper.selectOne(any())).thenReturn(null);
        assertThatThrownBy(() -> service.payTrade("trade", "WECHAT", "receipt", new java.math.BigDecimal("100")))
                .isInstanceOf(ServiceException.class);
        verifyNoInteractions(orders);
        verify(tradeMapper, never()).updateById(any(Trade.class));
    }

    /** 验证金额按两位小数四舍五入后不一致时拒绝入账，不修改交易支付状态。 */
    @Test
    void inconsistentRoundedAmountDoesNotWritePayment() {
        assertThatThrownBy(() -> service.payTrade("trade", "WECHAT", "receipt", new java.math.BigDecimal("100.005")))
                .isInstanceOfSatisfying(ServiceException.class,
                        error -> assertThat(error.getResultCode()).isEqualTo(ResultCode.PAY_INCONSISTENT_ERROR));
        assertThat(trade.getPayStatus()).isEqualTo(PayStatusEnum.UNPAID.name());
        verifyNoInteractions(orders);
        verify(tradeMapper, never()).updateById(any(Trade.class));
    }

    /** 验证通知金额核验通过后，按每个子订单自身应付金额入账，最后标记交易已支付。 */
    @Test
    void paysOrdersWithTheirOwnAmountsBeforeSavingTrade() {
        Order first = new Order();
        first.setSn("first");
        first.setFlowPrice(java.math.BigDecimal.valueOf(30D));
        Order second = new Order();
        second.setSn("second");
        second.setFlowPrice(java.math.BigDecimal.valueOf(70D));
        when(orders.list(org.mockito.ArgumentMatchers.<Wrapper<Order>>any())).thenReturn(List.of(first, second));

        service.payTrade("trade", "WECHAT", "receipt", new java.math.BigDecimal("100.004"));

        var sequence = inOrder(orders, tradeMapper);
        sequence.verify(orders).payOrder("first", "WECHAT", "receipt", first.getFlowPrice());
        sequence.verify(orders).payOrder("second", "WECHAT", "receipt", second.getFlowPrice());
        sequence.verify(tradeMapper).updateById(trade);
        assertThat(trade.getPayStatus()).isEqualTo(PayStatusEnum.PAID.name());
    }

    /** 验证子订单支付异常继续向上传播，供外层交易事务回滚，禁止标记交易已支付。 */
    @Test
    void orderPaymentFailurePropagatesWithoutSavingPaidTrade() {
        Order order = new Order();
        order.setSn("order");
        order.setFlowPrice(java.math.BigDecimal.valueOf(100D));
        when(orders.list(org.mockito.ArgumentMatchers.<Wrapper<Order>>any())).thenReturn(List.of(order));
        RuntimeException failure = new IllegalStateException("订单支付失败");
        doThrow(failure).when(orders).payOrder("order", "WECHAT", "receipt", order.getFlowPrice());

        assertThatThrownBy(() -> service.payTrade("trade", "WECHAT", "receipt", new java.math.BigDecimal("100"))).isSameAs(failure);
        assertThat(trade.getPayStatus()).isEqualTo(PayStatusEnum.UNPAID.name());
        verify(tradeMapper, never()).updateById(any(Trade.class));
    }

    /** 验证纯十进制回调及子单入账不丢失分位，仅作为计算精度样本，不代表数据库金额上限。 */
    @Test
    void paysExactCentsBeyondFloatingPointPrecision() {
        java.math.BigDecimal amount = new java.math.BigDecimal("90071992547409.91");
        trade.setFlowPrice(amount);
        Order order = new Order();
        order.setSn("exact-order");
        order.setFlowPrice(amount);
        when(orders.list(org.mockito.ArgumentMatchers.<Wrapper<Order>>any())).thenReturn(List.of(order));
        assertThatThrownBy(() -> service.payTrade("trade", "WECHAT", "receipt", amount.subtract(new java.math.BigDecimal("0.01"))))
                .isInstanceOf(ServiceException.class);
        verifyNoInteractions(orders);
        service.payTrade("trade", "WECHAT", "receipt", amount);
        verify(orders).payOrder("exact-order", "WECHAT", "receipt", amount);
        assertThat(trade.getPayStatus()).isEqualTo(PayStatusEnum.PAID.name());
    }
}
