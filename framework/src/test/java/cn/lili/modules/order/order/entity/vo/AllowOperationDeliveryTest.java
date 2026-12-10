package cn.lili.modules.order.order.entity.vo;

import cn.lili.modules.order.cart.entity.enums.DeliveryMethodEnum;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.enums.DeliverStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import org.junit.jupiter.api.Test;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 商家发货操作权限单元测试
 */
class AllowOperationDeliveryTest {

    /**
     * 验证未发货普通订单允许整单、拆单及无需物流发货。
     */
    @Test
    void undeliveredNormalOrderAllowsWholeSplitAndNoDelivery() {
        Order order = baseNormalOrder();
        order.setOrderStatus(OrderStatusEnum.UNDELIVERED.name());
        order.setDeliverStatus(DeliverStatusEnum.UNDELIVERED.name());

        AllowOperation allowOperation = new AllowOperation(order);

        assertThat(allowOperation.getShip()).isTrue();
        assertThat(allowOperation.getFulfillWhole()).isTrue();
        assertThat(allowOperation.getFulfillSplit()).isTrue();
        assertThat(allowOperation.getFulfillNoDelivery()).isTrue();
        assertThat(allowOperation.getShowLogistics()).isFalse();
    }

    /**
     * 验证部分发货订单在详情及列表中仅允许拆单发货。
     */
    @Test
    void partsDeliveredOrderOnlyAllowsSplitOnDetailAndList() {
        Order order = baseNormalOrder();
        order.setOrderStatus(OrderStatusEnum.PARTS_DELIVERED.name());
        order.setDeliverStatus(DeliverStatusEnum.PARTS_DELIVERED.name());

        AllowOperation detailOperation = new AllowOperation(order);
        assertThat(detailOperation.getShip()).isTrue();
        assertThat(detailOperation.getFulfillWhole()).isFalse();
        assertThat(detailOperation.getFulfillSplit()).isTrue();
        assertThat(detailOperation.getFulfillNoDelivery()).isFalse();
        assertThat(detailOperation.getShowLogistics()).isTrue();
        assertThat(detailOperation.getCancel()).isFalse();

        OrderSimpleVO simpleVO = new OrderSimpleVO();
        simpleVO.setOrderType(OrderTypeEnum.NORMAL.name());
        simpleVO.setOrderStatus(OrderStatusEnum.PARTS_DELIVERED.name());
        simpleVO.setDeliverStatus(DeliverStatusEnum.PARTS_DELIVERED.name());
        simpleVO.setPayStatus(PayStatusEnum.PAID.name());

        AllowOperation listOperation = new AllowOperation(simpleVO);
        assertThat(listOperation.getShip()).isTrue();
        assertThat(listOperation.getFulfillWhole()).isFalse();
        assertThat(listOperation.getFulfillSplit()).isTrue();
        assertThat(listOperation.getFulfillNoDelivery()).isFalse();
        assertThat(listOperation.getShowLogistics()).isTrue();
        assertThat(listOperation.getCancel()).isFalse();
    }

    /**
     * 验证待自提与待核销订单在详情及列表中均允许取消，保持两处口径一致。
     */
    @Test
    void stayPickedUpAndTakeOrdersAllowCancelOnDetailAndList() {
        for (OrderStatusEnum status : new OrderStatusEnum[]{OrderStatusEnum.STAY_PICKED_UP, OrderStatusEnum.TAKE}) {
            Order order = baseNormalOrder();
            order.setOrderStatus(status.name());
            order.setDeliverStatus(DeliverStatusEnum.UNDELIVERED.name());

            OrderSimpleVO simpleVO = new OrderSimpleVO();
            simpleVO.setOrderType(OrderTypeEnum.NORMAL.name());
            simpleVO.setOrderStatus(status.name());
            simpleVO.setDeliverStatus(DeliverStatusEnum.UNDELIVERED.name());
            simpleVO.setPayStatus(PayStatusEnum.PAID.name());

            assertThat(new AllowOperation(order).getCancel()).isTrue();
            assertThat(new AllowOperation(simpleVO).getCancel()).isTrue();
        }
    }

    /**
     * 构造使用物流配送的普通订单。
     *
     * @return 使用物流配送的普通订单
     */
    private Order baseNormalOrder() {
        Order order = new Order();
        order.setOrderType(OrderTypeEnum.NORMAL.name());
        order.setDeliveryMethod(DeliveryMethodEnum.LOGISTICS.name());
        order.setPayStatus(PayStatusEnum.PAID.name());
        return order;
    }
}
