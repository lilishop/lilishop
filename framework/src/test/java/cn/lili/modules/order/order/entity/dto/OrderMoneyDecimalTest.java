package cn.lili.modules.order.order.entity.dto;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.modules.appointment.service.AppointmentService;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.support.AfterSaleOrderItemSyncSupport;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.entity.vo.OrderInfoVO;
import cn.lili.modules.order.order.entity.vo.OrderSimpleVO;
import cn.lili.modules.order.order.entity.vo.OrderVO;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.wechat.entity.vo.WechatOrderVO;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 订单主金额的十进制保存、历史缓存、展示复制及退款申请回退回归。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class OrderMoneyDecimalTest {

    /**
     * 使用超出浮点精度的样本核对成交金额与展示复制，不代表数据库金额上限。
     */
    @Test
    void retainsExactAmountsAcrossEntitySnapshotsAndViews() {
        PriceDetailDTO detail = new PriceDetailDTO();
        detail.setGoodsPrice(new BigDecimal("90071992547409.91"));
        detail.setUpdatePrice(new BigDecimal("-0.01"));
        Order order = new Order();
        order.applyPriceDetail(detail);
        OrderItem item = new OrderItem();
        item.applyPriceDetail(detail);
        Trade trade = new Trade();
        trade.applyPriceDetail(detail);

        assertThat(order.getFlowPrice()).isEqualByComparingTo("90071992547409.90");
        assertThat(item.getFlowPrice()).isEqualByComparingTo(order.getFlowPrice());
        assertThat(trade.getFlowPrice()).isEqualByComparingTo(order.getFlowPrice());
        assertThat(new OrderInfoVO(order, null).getUpdatePrice()).isEqualByComparingTo("-0.01");
        assertThat(new OrderVO(order, List.of(item)).getFlowPrice()).isEqualByComparingTo(order.getFlowPrice());
        OrderSimpleVO summary = new OrderSimpleVO();
        summary.setFlowPrice(order.getFlowPrice());
        assertThat(new WechatOrderVO(summary).getFlowPrice()).isEqualByComparingTo(order.getFlowPrice());
        FastJsonRedisSerializer<Object> serializer = new FastJsonRedisSerializer<>(Object.class);
        Order restored = (Order) serializer.deserialize(serializer.serialize(order));
        assertThat(restored.getFlowPrice()).isEqualByComparingTo(order.getFlowPrice());
        assertThat(restored.getPriceDetailDTO().getFlowPrice()).isEqualByComparingTo(order.getFlowPrice());
    }

    /**
     * 历史带Double后缀缓存直接读为十进制，保留负改价及负退款记录，缺失退款仍为零。
     */
    @Test
    void readsLegacyOrderTradeAndItemCaches() {
        FastJsonRedisSerializer<Object> serializer = new FastJsonRedisSerializer<>(Object.class);
        String prefix = "{\"@type\":\"cn.lili.modules.order.order.entity.dos.";
        Order order = (Order) serializer.deserialize((prefix + "Order\",\"flowPrice\":0.29D,\"updatePrice\":-0.01D}").getBytes(StandardCharsets.UTF_8));
        Trade trade = (Trade) serializer.deserialize((prefix + "Trade\",\"flowPrice\":0.29D}").getBytes(StandardCharsets.UTF_8));
        OrderItem item = (OrderItem) serializer.deserialize((prefix + "OrderItem\",\"unitPrice\":0.10D,\"refundPrice\":-0.01D}").getBytes(StandardCharsets.UTF_8));
        assertThat(order.getFlowPrice()).isEqualByComparingTo("0.29");
        assertThat(order.getUpdatePrice()).isEqualByComparingTo("-0.01");
        assertThat(trade.getFlowPrice()).isEqualByComparingTo("0.29");
        assertThat(item.getUnitPrice()).isEqualByComparingTo("0.10");
        assertThat(item.getRefundPrice()).isEqualByComparingTo("-0.01");
        assertThat(new OrderItem().getRefundPrice()).isZero();
    }

    /**
     * 退款申请仅占位退货数量并标记退款中，不提前修改已退金额；取消后恢复占位数量，保留历史已退金额。
     */
    @Test
    void appliesAndCancelsRefundWithoutLosingCents() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "decimal-refund"), OrderItem.class);
        OrderItemService items = mock(OrderItemService.class);
        OrderItem item = new OrderItem();
        item.setSn("item");
        item.setNum(3);
        item.setReturnGoodsNumber(0);
        item.setAfterSaleStatus("NEW");
        item.setRefundPrice(new BigDecimal("0.10"));
        when(items.getOne(any(Wrapper.class))).thenReturn(item);
        AfterSaleOrderItemSyncSupport support = new AfterSaleOrderItemSyncSupport(items, mock(OrderService.class), mock(AppointmentService.class));
        AfterSale afterSale = new AfterSale();
        afterSale.setOrderSn("order");
        afterSale.setSkuId("sku");
        afterSale.setNum(1);
        afterSale.setApplyRefundPrice(new java.math.BigDecimal("0.20"));
        afterSale.setServiceStatus("APPLY");
        support.updateOrderItemAfterSaleStatus(afterSale);
        assertThat(item.getRefundPrice()).isEqualByComparingTo("0.10");
        assertThat(item.getReturnGoodsNumber()).isEqualTo(1);
        afterSale.setServiceStatus("BUYER_CANCEL");
        support.updateOrderItemAfterSaleStatus(afterSale);
        assertThat(item.getRefundPrice()).isEqualByComparingTo("0.10");
        assertThat(item.getReturnGoodsNumber()).isZero();
    }
}
