package cn.lili.modules.order.order.serviceimpl;

import java.math.BigDecimal;
import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.entity.enums.FlowTypeEnum;
import cn.lili.modules.order.order.mapper.StoreFlowMapper;
import cn.lili.modules.payment.service.RefundLogService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.Mockito.*;

/**
 * 统一活动结算的来源和退款边界测试，覆盖叠加促销标签、普通订单及累计数量分摊尾差。
 * 模拟存储验证协作，不代替真实数据库事务和旧金额迁移验收。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class ActivitySettlementTest {
    private final StoreFlowServiceImpl service = spy(new StoreFlowServiceImpl());
    private final StoreFlowMapper mapper = mock(StoreFlowMapper.class);

    /**
     * 固定雪花节点并初始化退款的模拟存储，不连接业务数据库。
     */
    @BeforeEach
    void setup() {
        SnowFlake.initialize(1, 1);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "refundLogService", mock(RefundLogService.class));
    }

    /**
     * 订单主类型决定唯一活动结算来源，不能由带优惠券的商品促销组合标签决定。
     */
    @Test
    void paymentAndCancellationUseExplicitOrderSettlementType() {
        for (String type : new String[]{"POINTS", "KANJIA"}) {
            Order order = new Order(); order.setOrderPromotionType(type);
            OrderItem item = item(); item.setPromotionType(type + ",COUPON");
            for (FlowTypeEnum direction : new FlowTypeEnum[]{FlowTypeEnum.PAY, FlowTypeEnum.REFUND}) {
                StoreFlow flow = new StoreFlow(order, item, direction);
                assertThat(flow.getOrderPromotionType()).isEqualTo(type + ",COUPON");
                assertThat(flow.getActivitySettlementType()).isEqualTo(type);
                assertThat(flow.getActivitySettlementPrice()).isEqualByComparingTo("10");
                assertThat(flow.getBillPrice()).isEqualByComparingTo("10");
            }
        }
    }

    /**
     * 普通订单不因商品标签中出现活动名而生成活动结算金额。
     */
    @Test
    void ordinaryOrderKeepsNoActivitySettlement() {
        Order order = new Order(); order.setOrderPromotionType("NORMAL");
        StoreFlow flow = new StoreFlow(order, item(), FlowTypeEnum.PAY);
        assertThat(flow.getActivitySettlementType()).isEqualTo("NONE");
        assertThat(flow.getActivitySettlementPrice()).isEqualByComparingTo("0");
    }

    /**
     * 三件商品逐件退款时分类冲回总额等于原活动金额，累计分摊吸收尾差且不重复增加商家退款金额。
     */
    @Test
    void partialRefundPreservesTypeAndTotalWithoutDoubleCountingBill() {
        StoreFlow pay = payment(); pay.setActivitySettlementType("POINTS"); pay.setActivitySettlementPrice(new BigDecimal("10"));
        doReturn(pay).when(service).getOne(any()); doReturn(0L).when(service).count(any());
        doReturn(true).when(service).save(any(StoreFlow.class)); doReturn(true).when(service).updateById(any(StoreFlow.class));
        when(mapper.getRefundNum("item")).thenReturn(0, 0, 1, 1, 2, 2);
        for (int i = 0; i < 3; i++) service.refundOrder(refund("refund-" + i));
        ArgumentCaptor<StoreFlow> captured = ArgumentCaptor.forClass(StoreFlow.class);
        verify(service, times(3)).save(captured.capture());
        assertThat(captured.getAllValues()).extracting(StoreFlow::getActivitySettlementType).containsOnly("POINTS");
        assertThat(captured.getAllValues()).extracting(StoreFlow::getActivitySettlementPrice)
                .containsExactly(new BigDecimal("3.33"), new BigDecimal("3.34"), new BigDecimal("3.33"));
        assertThat(captured.getAllValues()).extracting(StoreFlow::getBillPrice)
                .containsExactly(new BigDecimal("1.00"), new BigDecimal("1.00"), new BigDecimal("1.00"));
        assertThat(pay.getFullRefund()).isTrue();
    }

    /**
     * 抽奖奖品即使绕过售后入口直接调用退款流水服务，也不能冲回或重复支付商家结算。
     */
    @Test
    void lotteryRefundCannotCreateFinancialFlow() {
        StoreFlow pay = payment(); pay.setActivitySettlementType("LOTTERY"); pay.setActivitySettlementPrice(new BigDecimal("10"));
        doReturn(pay).when(service).getOne(any()); doReturn(0L).when(service).count(any());
        assertThatThrownBy(() -> service.refundOrder(refund("lottery"))).hasMessageContaining("不支持在线退款");
        verify(service, never()).save(any(StoreFlow.class)); verify(service, never()).updateById(any(StoreFlow.class));
    }

    /**
     * 已存在相同售后流水时不再次分摊活动金额或保存财务记录。
     */
    @Test
    void duplicateRefundDoesNotAllocateActivityAgain() {
        doReturn(payment()).when(service).getOne(any()); doReturn(1L).when(service).count(any());
        service.refundOrder(refund("duplicate"));
        verifyNoInteractions(mapper); verify(service, never()).save(any(StoreFlow.class));
    }

    /**
     * 构造约定结算价10元的单个商品项，用于付款和整单取消。
     *
     * @return 含完整价格明细的商品项
     */
    private OrderItem item() {
        PriceDetailDTO price = new PriceDetailDTO(); price.setGoodsPrice(java.math.BigDecimal.valueOf(20D)); price.setSettlementPrice(java.math.BigDecimal.valueOf(10D));
        OrderItem item = new OrderItem(); item.setPromotionType("POINTS,COUPON"); item.setNum(1); item.setPriceDetailDTO(price);
        return item;
    }

    /**
     * 构造三件商品的原付款，分类活动金额与原商家应结分别保存，不在合并时改变原财务口径。
     *
     * @return 已付款财务快照
     */
    private StoreFlow payment() {
        StoreFlow pay = new StoreFlow(); pay.setOrderItemSn("item"); pay.setNum(3); pay.setOrderPromotionType("POINTS,COUPON");
        pay.setCommissionPrice(BigDecimal.ZERO); pay.setDistributionRebate(BigDecimal.ZERO); pay.setSiteCouponCommission(BigDecimal.ZERO);
        pay.setFinalPrice(new BigDecimal("3")); pay.setBillPrice(new BigDecimal("3")); pay.setProfitSharing("{}");
        return pay;
    }

    /**
     * 构造退一件、现金退1元的售后通知。
     *
     * @param sn 售后编号，用于重复通知防重
     * @return 单次退款请求
     */
    private AfterSale refund(String sn) {
        AfterSale after = new AfterSale(); after.setSn(sn); after.setOrderItemSn("item");
        after.setNum(1); after.setActualRefundPrice(new java.math.BigDecimal("1")); return after;
    }
}
