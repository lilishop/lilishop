package cn.lili.modules.store;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.entity.enums.FlowTypeEnum;
import cn.lili.modules.order.order.mapper.StoreFlowMapper;
import cn.lili.modules.order.order.serviceimpl.StoreFlowServiceImpl;
import cn.lili.modules.payment.service.RefundLogService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 店铺流水金额精度、分摊计算及利润分配十进制回归，不连接数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class StoreFlowDecimalTest {

    private final StoreFlowServiceImpl service = spy(new StoreFlowServiceImpl());
    private final StoreFlowMapper mapper = mock(StoreFlowMapper.class);

    /** 初始化服务与模拟依赖，隔离数据库连接。 */
    @BeforeEach
    void setUp() {
        ReflectionTestUtils.setField(service, "baseMapper", mapper);
        ReflectionTestUtils.setField(service, "refundLogService", mock(RefundLogService.class));
    }

    /** 订单创建入账流水时，各明细金额直接承接价格明细BigDecimal值，不丢失分位精度。 */
    @Test
    void storeFlowCapturesExactDecimalPricesFromOrderPriceDetail() {
        Order order = new Order();
        order.setSn("O1001");
        order.setStoreId("store1");
        order.setStoreName("测试店铺");
        order.setMemberId("member1");
        order.setMemberName("买家");
        order.setPaymentMethod("WECHAT");
        order.setReceivableNo("recv1001");
        order.setOrderPromotionType("NORMAL");

        PriceDetailDTO price = new PriceDetailDTO();
        price.setOriginalPrice(new BigDecimal("105.00"));
        price.setGoodsPrice(new BigDecimal("105.00"));
        price.setCouponPrice(new BigDecimal("10.00"));
        price.setGiftCardPrice(new BigDecimal("5.00"));
        price.setPaidMemberSubsidy(new BigDecimal("3.00"));
        price.setPlatFormCommission(new BigDecimal("4.50"));
        price.setDistributionCommission(new BigDecimal("2.00"));
        price.setSiteCouponPrice(new BigDecimal("10.00"));
        price.setSiteCouponPoint(80.00D);
        price.setBillPrice(new BigDecimal("91.50"));

        OrderItem item = new OrderItem();
        item.setOrderSn("O1001");
        item.setSn("OI1001");
        item.setGoodsName("商品");
        item.setPromotionType("NORMAL");
        item.setFlowPrice(new BigDecimal("90.00"));
        item.setPriceDetailDTO(price);
        item.setPriceDetail(com.alibaba.fastjson2.JSON.toJSONString(price));

        StoreFlow flow = new StoreFlow(order, item, FlowTypeEnum.PAY);

        assertThat(flow.getFinalPrice()).isEqualByComparingTo("90.00");
        assertThat(flow.getGiftCardSubsidyPrice()).isEqualByComparingTo("5.00");
        assertThat(flow.getPaidMemberSubsidyPrice()).isEqualByComparingTo("3.00");
        assertThat(flow.getSettlementBasePrice()).isEqualByComparingTo("98.00");
        assertThat(flow.getCommissionPrice()).isEqualByComparingTo("4.50");
        assertThat(flow.getDistributionRebate()).isEqualByComparingTo("2.00");
        assertThat(flow.getBillPrice()).isEqualByComparingTo("91.50");
        assertThat(flow.getSiteCouponPrice()).isEqualByComparingTo("10.00");
        assertThat(flow.getSiteCouponPoint()).isEqualTo(20.00D);
        assertThat(flow.getSiteCouponCommission()).isEqualByComparingTo("2.00");
    }

    /** 退款流水按件数精确分摊佣金和平台补贴，并计算退款应冲减商家金额。 */
    @Test
    void refundOrderCalculatesProportionalDeductionsAndReversesBillPrice() {
        StoreFlow payFlow = new StoreFlow();
        payFlow.setOrderItemSn("OI2001");
        payFlow.setNum(2);
        payFlow.setFinalPrice(new BigDecimal("20.00"));
        payFlow.setCommissionPrice(new BigDecimal("2.00"));
        payFlow.setDistributionRebate(new BigDecimal("1.00"));
        payFlow.setSiteCouponCommission(new BigDecimal("2.00"));
        payFlow.setGiftCardSubsidyPrice(BigDecimal.ZERO);
        payFlow.setPaidMemberSubsidyPrice(BigDecimal.ZERO);
        payFlow.setSettlementBasePrice(new BigDecimal("20.00"));
        payFlow.setBillPrice(new BigDecimal("19.00"));
        payFlow.setFullRefund(false);
        payFlow.setProfitSharing("{}");

        doReturn(payFlow).when(service).getOne(any());
        doReturn(0L).when(service).count(any());
        doReturn(true).when(service).save(any(StoreFlow.class));
        doReturn(true).when(service).updateById(any(StoreFlow.class));
        when(mapper.getRefundNum("OI2001")).thenReturn(0);

        AfterSale afterSale = new AfterSale();
        afterSale.setSn("AS2001");
        afterSale.setOrderItemSn("OI2001");
        afterSale.setNum(1);
        afterSale.setActualRefundPrice(new BigDecimal("10.00"));

        service.refundOrder(afterSale);

        ArgumentCaptor<StoreFlow> captor = ArgumentCaptor.forClass(StoreFlow.class);
        verify(service).save(captor.capture());
        StoreFlow refundFlow = captor.getValue();

        assertThat(refundFlow.getFinalPrice()).isEqualByComparingTo("10.00");
        assertThat(refundFlow.getCommissionPrice()).isEqualByComparingTo("1.00");
        assertThat(refundFlow.getDistributionRebate()).isEqualByComparingTo("0.50");
        assertThat(refundFlow.getSiteCouponCommission()).isEqualByComparingTo("1.00");
        assertThat(refundFlow.getBillPrice()).isEqualByComparingTo("9.50");
        assertThat(payFlow.getFullRefund()).isFalse();
    }
}
