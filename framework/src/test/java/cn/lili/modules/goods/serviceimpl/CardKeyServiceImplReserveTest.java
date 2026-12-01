package cn.lili.modules.goods.serviceimpl;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.CardKey;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.enums.CardKeyStatusEnum;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.goods.mapper.CardKeyMapper;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.goods.support.CardKeyAllocationSupport;
import cn.lili.modules.goods.support.CardKeyPoolSupport;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.enums.OrderPromotionTypeEnum;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.order.mapper.OrderItemMapper;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.serviceimpl.ECouponFulfillmentService;
import cn.lili.modules.order.order.support.ECouponOrderLifecycleSupport;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 拼团 E_COUPON RESERVED 生命周期单元测试。
 */
class CardKeyServiceImplReserveTest {

    private CardKeyServiceImpl cardKeyService;
    private CardKeyMapper cardKeyMapper;
    private OrderMapper orderMapper;
    private OrderItemMapper orderItemMapper;
    private GoodsSkuMapper goodsSkuMapper;
    private CardKeyPoolSupport cardKeyPoolSupport;
    private ECouponOrderLifecycleSupport lifecycleSupport;

    /**
     * 初始化当前测试使用的MyBatis-Plus实体元数据。
     */
    @BeforeAll
    static void initEntityCache() {
        MapperBuilderAssistant assistant = new MapperBuilderAssistant(new MybatisConfiguration(), "");
        TableInfoHelper.initTableInfo(assistant, CardKey.class);
        TableInfoHelper.initTableInfo(assistant, Order.class);
        TableInfoHelper.initTableInfo(assistant, OrderItem.class);
    }

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        cardKeyMapper = mock(CardKeyMapper.class);
        orderMapper = mock(OrderMapper.class);
        orderItemMapper = mock(OrderItemMapper.class);
        goodsSkuMapper = mock(GoodsSkuMapper.class);
        cardKeyPoolSupport = mock(CardKeyPoolSupport.class);
        lifecycleSupport = mock(ECouponOrderLifecycleSupport.class);

        CardKeyAllocationSupport allocationSupport = new CardKeyAllocationSupport(
                cardKeyMapper, orderMapper, orderItemMapper, goodsSkuMapper, cardKeyPoolSupport);
        ECouponFulfillmentService fulfillmentService = new ECouponFulfillmentService(
                orderMapper, allocationSupport, lifecycleSupport, null, null);
        cardKeyService = new CardKeyServiceImpl(
                cardKeyMapper, allocationSupport, fulfillmentService, cardKeyPoolSupport,
                null, null, null, null, orderMapper, null);

        when(cardKeyMapper.updateById(any(CardKey.class))).thenReturn(1);
        when(cardKeyMapper.update(isNull(), any())).thenReturn(1);
        when(cardKeyMapper.selectCount(any())).thenReturn(0L);
    }

    /**
     * 验证订单预占卡密后将卡密标记为已预占。
     */
    @Test
    void reserveByOrderMarksCardsReserved() {
        Order order = pintuanOrder("PT-001");
        OrderItem orderItem = orderItem("PT-001", "item-1", "sku-1", 1);
        CardKey cardKey = unusedCard("card-1", "sku-1");
        GoodsSku sku = eCouponSku("sku-1");

        when(orderMapper.selectForUpdateBySn("PT-001")).thenReturn(order);
        when(orderItemMapper.selectList(any())).thenReturn(List.of(orderItem));
        when(goodsSkuMapper.selectById("sku-1")).thenReturn(sku);
        when(cardKeyMapper.selectForAllocate("sku-1", 1)).thenReturn(List.of(cardKey));

        cardKeyService.reserveByOrder("PT-001");

        assertThat(cardKey.getStatus()).isEqualTo(CardKeyStatusEnum.RESERVED.name());
        assertThat(cardKey.getOrderSn()).isEqualTo("PT-001");
        verify(cardKeyPoolSupport).syncSkuStock("sku-1");
    }

    /**
     * 验证确认预占后分配卡密并完成订单。
     */
    @Test
    void confirmReservationAndCompleteMarksAllocatedAndCompletesOrder() {
        Order order = pintuanOrder("PT-002");
        CardKey reserved = reservedCard("card-2", "sku-1", "PT-002");

        when(orderMapper.selectForUpdateBySn("PT-002")).thenReturn(order);
        when(cardKeyMapper.selectReservedByOrder("PT-002")).thenReturn(List.of(reserved));

        cardKeyService.confirmReservationAndComplete("PT-002");

        assertThat(reserved.getStatus()).isEqualTo(CardKeyStatusEnum.ALLOCATED.name());
        verify(lifecycleSupport).complete("PT-002");
    }

    /**
     * 验证释放预占后卡密恢复未使用状态。
     */
    @Test
    void releaseReservationReturnsCardsToUnused() {
        CardKey reserved = reservedCard("card-3", "sku-1", "PT-003");
        when(orderMapper.selectForUpdateBySn("PT-003")).thenReturn(pintuanOrder("PT-003"));
        when(cardKeyMapper.selectReservedByOrder("PT-003")).thenReturn(List.of(reserved));

        cardKeyService.releaseReservation("PT-003");

        verify(cardKeyMapper).update(isNull(), any());
        verify(cardKeyPoolSupport).syncSkuStock("sku-1");
        verify(lifecycleSupport, never()).complete(any());
    }

    /**
     * 验证卡池数量不足时预占失败。
     */
    @Test
    void reserveByOrderFailsWhenPoolInsufficient() {
        Order order = pintuanOrder("PT-004");
        OrderItem orderItem = orderItem("PT-004", "item-1", "sku-1", 2);
        GoodsSku sku = eCouponSku("sku-1");

        when(orderMapper.selectForUpdateBySn("PT-004")).thenReturn(order);
        when(orderItemMapper.selectList(any())).thenReturn(List.of(orderItem));
        when(goodsSkuMapper.selectById("sku-1")).thenReturn(sku);
        when(cardKeyMapper.selectForAllocate("sku-1", 2)).thenReturn(List.of(unusedCard("c1", "sku-1")));

        assertThrows(ServiceException.class, () -> cardKeyService.reserveByOrder("PT-004"));
    }

    /**
     * 构造卡密拼团订单测试数据。
     *
     * @param sn 订单编号
     * @return 卡密拼团订单测试数据
     */
    private Order pintuanOrder(String sn) {
        Order order = new Order();
        order.setSn(sn);
        order.setOrderType(OrderTypeEnum.E_COUPON.name());
        order.setOrderPromotionType(OrderPromotionTypeEnum.PINTUAN.name());
        order.setOrderStatus(OrderStatusEnum.PAID.name());
        order.setPayStatus(PayStatusEnum.PAID.name());
        order.setMemberId("member-1");
        return order;
    }

    /**
     * 构造订单项测试数据。
     *
     * @param orderSn 订单编号
     * @param itemSn  订单项编号
     * @param skuId   SKU ID
     * @param num     增量或数量
     * @return 订单项测试数据
     */
    private OrderItem orderItem(String orderSn, String itemSn, String skuId, int num) {
        OrderItem item = new OrderItem();
        item.setOrderSn(orderSn);
        item.setSn(itemSn);
        item.setSkuId(skuId);
        item.setNum(num);
        return item;
    }

    /**
     * 构造卡密商品SKU测试数据。
     *
     * @param skuId SKU ID
     * @return 卡密商品SKU测试数据
     */
    private GoodsSku eCouponSku(String skuId) {
        GoodsSku sku = new GoodsSku();
        sku.setId(skuId);
        sku.setGoodsType(GoodsTypeEnum.E_COUPON.name());
        return sku;
    }

    /**
     * 构造未使用状态的卡密记录。
     *
     * @param id    测试数据ID
     * @param skuId SKU ID
     * @return 未使用状态的卡密记录
     */
    private CardKey unusedCard(String id, String skuId) {
        CardKey cardKey = new CardKey();
        cardKey.setId(id);
        cardKey.setSkuId(skuId);
        cardKey.setStatus(CardKeyStatusEnum.UNUSED.name());
        return cardKey;
    }

    /**
     * 构造已预占状态的卡密记录。
     *
     * @param id      测试数据ID
     * @param skuId   SKU ID
     * @param orderSn 订单编号
     * @return 已预占状态的卡密记录
     */
    private CardKey reservedCard(String id, String skuId, String orderSn) {
        CardKey cardKey = unusedCard(id, skuId);
        cardKey.setStatus(CardKeyStatusEnum.RESERVED.name());
        cardKey.setOrderSn(orderSn);
        return cardKey;
    }

}
