package cn.lili.modules.order.order.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.mapper.AfterSaleMapper;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderComplaint;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dto.OrderComplaintDTO;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.entity.vo.OrderComplaintOperationParams;
import cn.lili.modules.order.order.entity.vo.OrderComplaintSearchParams;
import cn.lili.modules.order.order.entity.vo.StoreAppealVO;
import cn.lili.modules.order.order.mapper.OrderComplaintMapper;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 售后投诉权限、资格、防重、历史兼容及裁决边界单元测试。
 * 锁定读SQL在本测试核验；真实数据库并发及事务回滚需独立集成验收。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
class AfterSaleComplaintServiceTest {
    private OrderComplaintServiceImpl service;
    private AfterSaleMapper afterSaleMapper;
    private OrderComplaintMapper complaintMapper;
    private OrderService orderService;
    private OrderItemService orderItemService;
    private MockedStatic<UserContext> userContext;
    private AfterSale afterSale;
    private OrderComplaintDTO dto;

    /** 初始化独立模拟依赖与成交、售后快照，不连接业务数据库。 */
    @BeforeEach
    void setUp() {
        MapperBuilderAssistant assistant = new MapperBuilderAssistant(new MybatisConfiguration(), "complaint-test");
        TableInfoHelper.initTableInfo(assistant, AfterSale.class);
        TableInfoHelper.initTableInfo(assistant, OrderComplaint.class);
        service = spy(new OrderComplaintServiceImpl());
        afterSaleMapper = mock(AfterSaleMapper.class);
        complaintMapper = mock(OrderComplaintMapper.class);
        orderService = mock(OrderService.class);
        orderItemService = mock(OrderItemService.class);
        ReflectionTestUtils.setField(service, "afterSaleMapper", afterSaleMapper);
        ReflectionTestUtils.setField(service, "baseMapper", complaintMapper);
        ReflectionTestUtils.setField(service, "orderService", orderService);
        ReflectionTestUtils.setField(service, "orderItemService", orderItemService);
        AuthUser user = new AuthUser();
        user.setId("buyer");
        user.setRole(UserEnums.MEMBER);
        userContext = mockStatic(UserContext.class);
        userContext.when(UserContext::getCurrentUser).thenReturn(user);
        afterSale = new AfterSale();
        afterSale.setSn("AS-1");
        afterSale.setOrderSn("ORDER-1");
        afterSale.setOrderItemSn("ITEM-1");
        afterSale.setMemberId("buyer");
        afterSale.setStoreId("store");
        afterSale.setServiceStatus("REFUSE");
        afterSale.setAuditRemark("商家拒绝原因");
        afterSale.setApplyRefundPrice(new BigDecimal("12.34"));
        afterSale.setNum(1);
        afterSale.setGoodsName("已下架的成交商品");
        afterSale.setSkuId("SKU-1");
        dto = new OrderComplaintDTO();
        dto.setAfterSaleSn("AS-1");
        dto.setComplainTopic("售后争议");
        dto.setContent("对商家处理有异议");
        when(afterSaleMapper.selectOne(any())).thenReturn(afterSale);
        when(complaintMapper.selectList(any())).thenReturn(List.of());
        doReturn(true).when(service).save(any(OrderComplaint.class));
    }

    /** 释放线程静态上下文，避免测试间串号。 */
    @AfterEach
    void tearDown() {
        userContext.close();
    }

    /** 仅支持拒绝与终止，并从快照取金额、数量，不读取实时商品或修改订单投诉状态。 */
    @ParameterizedTest
    @ValueSource(strings = {"REFUSE", "SELLER_TERMINATION"})
    void createsFromAfterSaleSnapshot(String status) {
        afterSale.setServiceStatus(status);
        stubOrder();
        OrderComplaint complaint = service.addOrderComplain(dto);
        assertThat(complaint.getAfterSaleSn()).isEqualTo("AS-1");
        assertThat(complaint.getOrderItemSn()).isEqualTo("ITEM-1");
        assertThat(complaint.getAfterSaleStatus()).isEqualTo(status);
        assertThat(complaint.getAfterSaleRemark()).isEqualTo("商家拒绝原因");
        assertThat(complaint.getApplyRefundPrice()).isEqualByComparingTo("12.34");
        assertThat(complaint.getNum()).isEqualTo(1);
        assertThat(complaint.getGoodsName()).isEqualTo("已下架的成交商品");
        assertThat(complaint.getGoodsPrice()).isEqualByComparingTo("20.00");
        assertThat(complaint.getImages()).isEmpty();
        verify(afterSaleMapper, never()).updateById(any(AfterSale.class));
        verify(orderItemService, never()).updateOrderItemsComplainStatus(any(), any(), any(), any());
    }

    /** 正常处理中、取消和完成状态都不允许绕过入口直接投诉。 */
    @ParameterizedTest
    @ValueSource(strings = {"APPLY", "PASS", "BUYER_RETURN", "SELLER_CONFIRM", "WAIT_REFUND", "COMPLETE", "BUYER_CANCEL"})
    void rejectsOtherStates(String status) {
        afterSale.setServiceStatus(status);
        assertFailure(ResultCode.COMPLAINT_AFTER_SALE_STATUS_ERROR);
        verifyNoInteractions(complaintMapper, orderService, orderItemService);
    }

    /** 非本人售后不能读取投诉或形成投诉记录。 */
    @Test
    void rejectsAnotherBuyer() {
        afterSale.setMemberId("other-buyer");
        assertFailure(ResultCode.USER_AUTHORITY_ERROR);
        verifyNoInteractions(complaintMapper, orderService, orderItemService);
    }

    /** 服务层同样拒绝空白和超长内容，不能仅依赖控制器Bean校验。 */
    @Test
    void rejectsInvalidContent() {
        dto.setContent(" ");
        assertFailure(ResultCode.PARAMS_ERROR);
        dto.setContent("字".repeat(256));
        assertFailure(ResultCode.PARAMS_ERROR);
        verifyNoInteractions(complaintMapper, orderService, orderItemService);
    }

    /** 不存在和逻辑删除售后均不可作为新投诉依据。 */
    @Test
    void rejectsMissingAndDeletedAfterSale() {
        when(afterSaleMapper.selectOne(any())).thenReturn(null);
        assertFailure(ResultCode.COMPLAINT_AFTER_SALE_EMPTY);
        when(afterSaleMapper.selectOne(any())).thenReturn(afterSale);
        afterSale.setDeleteFlag(true);
        assertFailure(ResultCode.COMPLAINT_AFTER_SALE_EMPTY);
    }

    /** 防重使用锁定读且仅排除结束状态，等待锁后不会使用旧事务快照。 */
    @Test
    @SuppressWarnings("unchecked")
    void rejectsActiveComplaintAndUsesCurrentReads() {
        when(complaintMapper.selectList(any())).thenReturn(List.of(new OrderComplaint()));
        assertFailure(ResultCode.COMPLAINT_AFTER_SALE_DUPLICATE);
        ArgumentCaptor<Wrapper<AfterSale>> saleQuery = ArgumentCaptor.forClass(Wrapper.class);
        verify(afterSaleMapper).selectOne(saleQuery.capture());
        assertThat(saleQuery.getValue().getSqlSegment()).endsWith("FOR UPDATE");
        ArgumentCaptor<Wrapper<OrderComplaint>> complaintQuery = ArgumentCaptor.forClass(Wrapper.class);
        verify(complaintMapper).selectList(complaintQuery.capture());
        assertThat(complaintQuery.getValue().getSqlSegment()).contains("after_sale_sn", "NOT IN").endsWith("FOR UPDATE");
        verifyNoInteractions(orderService, orderItemService);
    }

    /** 已撤销、已完成历史不占用发起资格，由查询排除终态；不同售后独立防重。 */
    @Test
    void queryExcludesClosedAndMatchesExactAfterSale() {
        OrderComplaintSearchParams params = new OrderComplaintSearchParams();
        params.setAfterSaleSn("AS-1");
        params.setActiveOnly(true);
        var query = params.lambdaQueryWrapper();
        assertThat(query.getSqlSegment()).contains("after_sale_sn =", "NOT IN");
        assertThat(query.getParamNameValuePairs().values()).contains("AS-1", "CANCEL", "COMPLETE");
    }

    /** 售后关联的订单项不匹配时不得写投诉，防止损坏数据跨订单归属。 */
    @Test
    void rejectsInconsistentOrderItem() {
        stubOrder();
        OrderItem otherItem = new OrderItem();
        otherItem.setOrderSn("other-order");
        when(orderItemService.getBySn("ITEM-1")).thenReturn(otherItem);
        assertFailure(ResultCode.COMPLAINT_ORDER_ITEM_EMPTY_ERROR);
        verify(service, never()).save(any(OrderComplaint.class));
    }

    /** 已结束投诉不允许重新激活，否则会绕过同一售后的未结束投诉限制。 */
    @ParameterizedTest
    @ValueSource(strings = {"CANCEL", "COMPLETE"})
    void closedComplaintCannotReopen(String status) {
        OrderComplaint existing = complaint(status);
        doReturn(existing).when(service).getById("C-1");
        OrderComplaintOperationParams params = new OrderComplaintOperationParams();
        params.setComplainId("C-1");
        params.setComplainStatus("COMMUNICATION");
        assertThat(assertThrows(ServiceException.class, () -> service.updateOrderComplainByStatus(params)).getResultCode())
                .isEqualTo(ResultCode.COMPLAINT_STATUS_CHANGED);
        StoreAppealVO appeal = new StoreAppealVO();
        appeal.setOrderComplaintId("C-1");
        assertThat(assertThrows(ServiceException.class, () -> service.appeal(appeal)).getResultCode())
                .isEqualTo(ResultCode.COMPLAINT_STATUS_CHANGED);
    }

    /** 裁决只更新投诉，不读取或更新售后及订单退款链路，兼容历史订单投诉。 */
    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void arbitrationOnlyRecordsResult(boolean legacy) {
        OrderComplaint existing = complaint("WAIT_ARBITRATION");
        if (legacy) existing.setAfterSaleSn(null);
        doReturn(existing).when(service).getById("C-1");
        doReturn(true).when(service).update(any(OrderComplaint.class), any(Wrapper.class));
        OrderComplaintOperationParams params = new OrderComplaintOperationParams();
        params.setComplainId("C-1");
        params.setComplainStatus("COMPLETE");
        params.setArbitrationResult("建议商家与买家协商");
        assertThat(service.updateOrderComplainByStatus(params).getArbitrationResult()).isEqualTo("建议商家与买家协商");
        verifyNoInteractions(afterSaleMapper, orderService, orderItemService);
    }

    /** 构造属于当前买家的投诉，用于权限与状态更新测试。 */
    private OrderComplaint complaint(String status) {
        OrderComplaint existing = new OrderComplaint();
        existing.setId("C-1");
        existing.setMemberId("buyer");
        existing.setAfterSaleSn("AS-1");
        existing.setComplainStatus(status);
        return existing;
    }

    /** 使用成交快照构造订单，订单商品总数量与本次售后数量不同。 */
    private void stubOrder() {
        Order order = new Order();
        order.setSn("ORDER-1");
        order.setMemberId("buyer");
        order.setStoreId("store");
        order.setGoodsNum(5);
        PriceDetailDTO price = new PriceDetailDTO();
        price.setBillPrice(new BigDecimal("100.00"));
        price.setFreightPrice(BigDecimal.ZERO);
        order.setPriceDetailDTO(price);
        when(orderService.getBySn("ORDER-1")).thenReturn(order);
        OrderItem item = new OrderItem();
        item.setSn("ITEM-1");
        item.setOrderSn("ORDER-1");
        item.setUnitPrice(new BigDecimal("20.00"));
        when(orderItemService.getBySn("ITEM-1")).thenReturn(item);
    }

    /** 断言服务层拒绝指定非法请求并保留业务错误码。 */
    private void assertFailure(ResultCode expected) {
        assertThat(assertThrows(ServiceException.class, () -> service.addOrderComplain(dto)).getResultCode()).isEqualTo(expected);
    }
}
