package cn.lili.modules.promotion.serviceimpl;

import cn.lili.common.security.OperationalJudgment;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.ReceiptService;
import cn.lili.modules.order.order.support.OrderStatusSupport;
import cn.lili.modules.order.order.support.OrderPaymentSupport;
import cn.lili.modules.order.trade.service.OrderLogService;
import cn.lili.modules.promotion.service.PickupCardOrderService;
import cn.lili.modules.promotion.support.LotteryOrderSupport;
import cn.lili.modules.system.service.SettingService;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.common.properties.RocketmqCustomProperties;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.test.util.ReflectionTestUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.Mockito.*;

/**
 * 通用订单入口对奖品订单的路由和保护测试，避免绕过领奖状态、地址冻结或收货结算。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class LotteryOrderRoutingTest {
    private final LotteryOrderSupport lottery = mock(LotteryOrderSupport.class);
    private final OrderMapper orders = mock(OrderMapper.class);
    private final OrderItemService items = mock(OrderItemService.class);
    private final LiliMessageTemplate messages = mock(LiliMessageTemplate.class);
    private final OrderService service = mock(OrderService.class);
    private final OrderStatusSupport statuses = new OrderStatusSupport(orders, items, mock(OrderLogService.class),
            mock(PickupCardOrderService.class), mock(SettingService.class), messages, mock(RocketmqCustomProperties.class),
            mock(ApplicationEventPublisher.class), mock(ReceiptService.class), mock(OrderPaymentSupport.class));
    private Order order;

    /**
     * 初始化抽奖订单和通用状态入口依赖。
     */
    @BeforeEach
    void setup() {
        ReflectionTestUtils.setField(statuses, "lotteryOrders", lottery);
        order = new Order(); order.setSn("LOclaim"); order.setOrderPromotionType("LOTTERY");
        when(service.getBySn("LOclaim")).thenReturn(order);
    }

    /**
     * 通用订单确认收货必须进入奖品统一结算，不发布普通销量与购物积分消息。
     */
    @Test
    void normalReceiptEntryUsesLotterySettlementOnly() {
        statuses.complete(order, "LOclaim");
        verify(lottery).complete(order); verifyNoInteractions(orders, items, messages);
    }

    /**
     * 即使绕过前端按钮，取消和地址修改接口也必须拒绝奖品订单。
     */
    @Test
    void cancellationAndAddressChangesAreRejectedByBackend() {
        try (var permission = mockStatic(OperationalJudgment.class)) {
            permission.when(() -> OperationalJudgment.judgment(order)).thenReturn(order);
            assertThatThrownBy(() -> statuses.cancel("LOclaim", "取消", service)).hasMessageContaining("不允许取消");
            assertThatThrownBy(() -> statuses.updateConsignee("LOclaim", null, service)).hasMessageContaining("地址已冻结");
            verifyNoInteractions(orders, items, messages, lottery);
        }
    }
}
