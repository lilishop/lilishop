package cn.lili.modules.order.order.serviceimpl;

import cn.lili.modules.distribution.service.DistributionOrderService;
import cn.lili.modules.finance.entity.dto.FinanceStoreFlowSearchParams;
import cn.lili.modules.finance.serviceimpl.FinanceExportServiceImpl;
import cn.lili.modules.member.service.MemberOrderPointService;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.entity.enums.FlowTypeEnum;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.mapper.StoreFlowMapper;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.StoreFlowService;
import cn.lili.modules.payment.service.RefundLogService;
import cn.lili.modules.store.entity.dos.Bill;
import cn.lili.modules.store.entity.enums.BillStatusEnum;
import cn.lili.modules.store.entity.enums.StoreCommissionModeEnum;
import cn.lili.modules.store.entity.vos.StoreFlowPayDownloadVO;
import cn.lili.modules.store.entity.vos.StoreFlowRefundDownloadVO;
import cn.lili.modules.store.support.BillQuerySupport;
import cn.lili.modules.wallet.service.WalletLogService;
import com.alibaba.fastjson2.JSON;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.apache.poi.ss.usermodel.Row;
import org.apache.poi.ss.usermodel.Sheet;
import org.apache.poi.ss.usermodel.Workbook;
import org.apache.poi.xssf.usermodel.XSSFWorkbook;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.mock.web.MockHttpServletResponse;

import java.io.ByteArrayInputStream;
import java.math.BigDecimal;
import java.util.Date;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 商家流水佣金对账快照与财务导出单元测试，验证支付冻结、售后沿用及 Excel 导出列值。
 *
 * @author Bulbasaur
 * @since 2026-12-14
 */
@ExtendWith(MockitoExtension.class)
class StoreFlowCommissionSnapshotTest {

    @Mock
    private StoreFlowMapper storeFlowMapper;
    @Mock
    private OrderMapper orderMapper;
    @Mock
    private OrderItemService orderItemService;
    @Mock
    private RefundLogService refundLogService;
    @Mock
    private BillQuerySupport billQueries;
    @Mock
    private DistributionOrderService distributionOrderService;
    @Mock
    private MemberOrderPointService memberOrderPointService;
    @Mock
    private OrderService orderService;
    @Mock
    private WalletLogService walletLogService;
    @Mock
    private StoreFlowService storeFlowService;

    /**
     * 支付流水应从订单项价格快照冻结佣金来源与比例；历史缺失来源字段时默认兼容为 CATEGORY。
     */
    @Test
    void payFlowFreezesCommissionModeAndRateSnapshot() {
        Order order = new Order();
        order.setSn("O20261214001");
        order.setStoreId("store-1");
        order.setStoreName("旗舰店");
        order.setMemberId("m-1");
        order.setMemberName("buyer");
        order.setOrderPromotionType("NORMAL");

        PriceDetailDTO storePrice = new PriceDetailDTO();
        storePrice.setGoodsPrice(new BigDecimal("200.00"));
        storePrice.setPlatFormCommissionMode(StoreCommissionModeEnum.STORE.name());
        storePrice.setPlatFormCommissionPoint(5.5D);

        OrderItem storeItem = new OrderItem();
        storeItem.setOrderSn(order.getSn());
        storeItem.setSn("OI001");
        storeItem.setGoodsName("咖啡机");
        storeItem.setPriceDetail(JSON.toJSONString(storePrice));

        StoreFlow storeFlow = new StoreFlow(order, storeItem, FlowTypeEnum.PAY);
        assertThat(storeFlow.getCommissionMode()).isEqualTo("STORE");
        assertThat(storeFlow.getCommissionRate()).isEqualByComparingTo("5.50");
        assertThat(storeFlow.getCommissionPrice()).isEqualByComparingTo("11.00");

        // 历史未落库来源字段的订单项，兼容回退为 CATEGORY
        PriceDetailDTO legacyPrice = new PriceDetailDTO();
        legacyPrice.setGoodsPrice(new BigDecimal("100.00"));
        legacyPrice.setPlatFormCommissionPoint(10D);
        OrderItem legacyItem = new OrderItem();
        legacyItem.setOrderSn(order.getSn());
        legacyItem.setSn("OI002");
        legacyItem.setGoodsName("历史商品");
        legacyItem.setPriceDetail(JSON.toJSONString(legacyPrice));

        StoreFlow legacyFlow = new StoreFlow(order, legacyItem, FlowTypeEnum.PAY);
        assertThat(legacyFlow.getCommissionMode()).isEqualTo("CATEGORY");
        assertThat(legacyFlow.getCommissionRate()).isEqualByComparingTo("10.00");
    }

    /**
     * 售后退款流水应沿用原支付流水的佣金来源与比例快照，确保退款对账口径一致。
     */
    @Test
    void refundFlowInheritsPayFlowCommissionSnapshot() {
        StoreFlowServiceImpl service = new StoreFlowServiceImpl(
                storeFlowMapper,
                orderMapper,
                orderItemService,
                refundLogService,
                billQueries,
                distributionOrderService,
                memberOrderPointService
        );

        StoreFlow payFlow = new StoreFlow();
        payFlow.setOrderItemSn("OI001");
        payFlow.setNum(2);
        payFlow.setFinalPrice(new BigDecimal("200.00"));
        payFlow.setCommissionMode("STORE");
        payFlow.setCommissionRate(new BigDecimal("5.50"));
        payFlow.setCommissionPrice(new BigDecimal("11.00"));
        payFlow.setDistributionRebate(BigDecimal.ZERO);
        payFlow.setSiteCouponCommission(BigDecimal.ZERO);
        payFlow.setGiftCardSubsidyPrice(BigDecimal.ZERO);
        payFlow.setSettlementBasePrice(new BigDecimal("200.00"));
        payFlow.setPaidMemberSubsidyPrice(BigDecimal.ZERO);
        payFlow.setActivitySettlementType("NONE");
        payFlow.setActivitySettlementPrice(BigDecimal.ZERO);

        when(storeFlowMapper.selectOne(any())).thenReturn(payFlow);
        when(storeFlowMapper.selectCount(any())).thenReturn(0L);
        when(storeFlowMapper.getRefundNum("OI001")).thenReturn(0);

        AfterSale afterSale = new AfterSale();
        afterSale.setSn("AS001");
        afterSale.setOrderSn("O20261214001");
        afterSale.setOrderItemSn("OI001");
        afterSale.setStoreId("store-1");
        afterSale.setStoreName("旗舰店");
        afterSale.setNum(1);
        afterSale.setActualRefundPrice(new BigDecimal("100.00"));

        service.refundOrder(afterSale);

        ArgumentCaptor<StoreFlow> captor = ArgumentCaptor.forClass(StoreFlow.class);
        verify(storeFlowMapper).insert(captor.capture());
        StoreFlow refundFlow = captor.getValue();
        assertThat(refundFlow.getCommissionMode()).isEqualTo("STORE");
        assertThat(refundFlow.getCommissionRate()).isEqualByComparingTo("5.50");
        assertThat(refundFlow.getCommissionPrice()).isEqualByComparingTo("5.50");
    }

    /**
     * 店铺流水 Excel 导出应包含佣金来源（中文文案）和佣金比例列，且兼容历史空快照行不抛异常。
     */
    @Test
    void exportStoreFlowWritesCommissionModeAndRateAndHandlesLegacyNulls() throws Exception {
        FinanceExportServiceImpl exportService = new FinanceExportServiceImpl(
                billQueries,
                storeFlowService,
                orderService,
                refundLogService,
                walletLogService
        );

        StoreFlow storeModeRow = new StoreFlow();
        storeModeRow.setCreateTime(new Date());
        storeModeRow.setFlowType("PAY");
        storeModeRow.setOrderSn("O1");
        storeModeRow.setStoreName("测试店");
        storeModeRow.setGoodsName("商品A");
        storeModeRow.setNum(1);
        storeModeRow.setFinalPrice(new BigDecimal("100.00"));
        storeModeRow.setGiftCardSubsidyPrice(BigDecimal.ZERO);
        storeModeRow.setActivitySettlementType("NONE");
        storeModeRow.setActivitySettlementPrice(BigDecimal.ZERO);
        storeModeRow.setSettlementBasePrice(new BigDecimal("100.00"));
        storeModeRow.setCommissionMode("STORE");
        storeModeRow.setCommissionRate(new BigDecimal("5.50"));
        storeModeRow.setCommissionPrice(new BigDecimal("5.50"));
        storeModeRow.setSiteCouponCommission(BigDecimal.ZERO);
        storeModeRow.setDistributionRebate(BigDecimal.ZERO);
        storeModeRow.setBillPrice(new BigDecimal("94.50"));
        storeModeRow.setPaymentName("WECHAT");

        StoreFlow legacyNullRow = new StoreFlow();
        legacyNullRow.setCreateTime(new Date());
        legacyNullRow.setFlowType("PAY");
        legacyNullRow.setOrderSn("O2");
        legacyNullRow.setStoreName("老店");
        legacyNullRow.setGoodsName("历史商品");
        legacyNullRow.setNum(1);
        legacyNullRow.setFinalPrice(new BigDecimal("50.00"));
        legacyNullRow.setCommissionMode(null);
        legacyNullRow.setCommissionRate(null);
        legacyNullRow.setCommissionPrice(BigDecimal.ZERO);
        legacyNullRow.setBillPrice(new BigDecimal("50.00"));

        Page<StoreFlow> page = new Page<>(1, 1000, 2);
        page.setRecords(List.of(storeModeRow, legacyNullRow));
        when(storeFlowService.count(any())).thenReturn(2L);
        when(storeFlowService.page(any(), any())).thenReturn(page);

        MockHttpServletResponse response = new MockHttpServletResponse();
        exportService.exportStoreFlow(response, new FinanceStoreFlowSearchParams());

        try (Workbook wb = new XSSFWorkbook(new ByteArrayInputStream(response.getContentAsByteArray()))) {
            Sheet sheet = wb.getSheet("店铺流水");
            Row header = sheet.getRow(0);
            assertThat(header.getCell(12).getStringCellValue()).isEqualTo("佣金来源");
            assertThat(header.getCell(13).getStringCellValue()).isEqualTo("佣金比例(%)");
            Row row1 = sheet.getRow(1);
            assertThat(row1.getCell(12).getStringCellValue()).isEqualTo("按店铺比例");
            assertThat(row1.getCell(13).getNumericCellValue()).isEqualTo(5.5D);
            Row row2 = sheet.getRow(2);
            assertThat(row2.getCell(12).getStringCellValue()).isEmpty();
        }
    }

    /**
     * 结算单 Excel 导出中的入账订单与退款订单 Sheet 均应输出“佣金来源”与“佣金比例(%)”列并正确转换中文文案。
     */
    @Test
    void exportBillWritesCommissionModeAndRateInPayAndRefundSheets() throws Exception {
        FinanceExportServiceImpl exportService = new FinanceExportServiceImpl(
                billQueries,
                storeFlowService,
                orderService,
                refundLogService,
                walletLogService
        );

        Bill bill = new Bill();
        bill.setId("bill-1");
        bill.setSn("B20261214001");
        bill.setStoreName("旗舰店");
        bill.setBillStatus(BillStatusEnum.OUT.name());
        bill.setCreateTime(new Date());
        bill.setStartTime(new Date());
        bill.setEndTime(new Date());
        bill.setOrderPrice(new BigDecimal("200.00"));
        bill.setCommissionPrice(new BigDecimal("11.00"));
        bill.setBillPrice(new BigDecimal("189.00"));
        when(billQueries.getById("bill-1")).thenReturn(bill);

        StoreFlowPayDownloadVO payVO = new StoreFlowPayDownloadVO();
        payVO.setCreateTime(new Date());
        payVO.setOrderSn("O20261214001");
        payVO.setStoreName("旗舰店");
        payVO.setGoodsName("咖啡机");
        payVO.setNum(1);
        payVO.setFinalPrice(new BigDecimal("200.00"));
        payVO.setSettlementBasePrice(new BigDecimal("200.00"));
        payVO.setCommissionMode("STORE");
        payVO.setCommissionRate(new BigDecimal("5.50"));
        payVO.setCommissionPrice(new BigDecimal("11.00"));
        payVO.setBillPrice(new BigDecimal("189.00"));
        when(storeFlowService.getStoreFlowPayDownloadVO(any())).thenReturn(List.of(payVO));

        StoreFlowRefundDownloadVO refundVO = new StoreFlowRefundDownloadVO();
        refundVO.setCreateTime(new Date());
        refundVO.setOrderSn("O20261214001");
        refundVO.setRefundSn("AS001");
        refundVO.setStoreName("旗舰店");
        refundVO.setGoodsName("咖啡机");
        refundVO.setNum(1);
        refundVO.setFinalPrice(new BigDecimal("100.00"));
        refundVO.setSettlementBasePrice(new BigDecimal("100.00"));
        refundVO.setCommissionMode("CATEGORY");
        refundVO.setCommissionRate(new BigDecimal("10.00"));
        refundVO.setCommissionPrice(new BigDecimal("10.00"));
        refundVO.setBillPrice(new BigDecimal("90.00"));
        when(storeFlowService.getStoreFlowRefundDownloadVO(any())).thenReturn(List.of(refundVO));

        MockHttpServletResponse response = new MockHttpServletResponse();
        exportService.exportBill(response, "bill-1");

        try (Workbook wb = new XSSFWorkbook(new ByteArrayInputStream(response.getContentAsByteArray()))) {
            Sheet paySheet = wb.getSheet("入账订单");
            int payModeCol = findHeaderColumn(paySheet.getRow(0), "佣金来源");
            int payRateCol = findHeaderColumn(paySheet.getRow(0), "佣金比例(%)");
            assertThat(payModeCol).isGreaterThanOrEqualTo(0);
            assertThat(payRateCol).isGreaterThanOrEqualTo(0);
            assertThat(paySheet.getRow(1).getCell(payModeCol).getStringCellValue()).isEqualTo("按店铺比例");
            assertThat(paySheet.getRow(1).getCell(payRateCol).getNumericCellValue()).isEqualTo(5.5D);

            Sheet refundSheet = wb.getSheet("退款订单");
            int refundModeCol = findHeaderColumn(refundSheet.getRow(0), "佣金来源");
            int refundRateCol = findHeaderColumn(refundSheet.getRow(0), "佣金比例(%)");
            assertThat(refundModeCol).isGreaterThanOrEqualTo(0);
            assertThat(refundRateCol).isGreaterThanOrEqualTo(0);
            assertThat(refundSheet.getRow(1).getCell(refundModeCol).getStringCellValue()).isEqualTo("按商品分类");
            assertThat(refundSheet.getRow(1).getCell(refundRateCol).getNumericCellValue()).isEqualTo(10.0D);
        }
    }

    /**
     * 在表头行中按列名查找对应的单元格索引。
     *
     * @param headerRow 表头行
     * @param title     目标列标题
     * @return 匹配列索引；未找到时返回 -1
     */
    private int findHeaderColumn(Row headerRow, String title) {
        for (int i = 0; i < headerRow.getLastCellNum(); i++) {
            if (headerRow.getCell(i) != null && title.equals(headerRow.getCell(i).getStringCellValue())) {
                return i;
            }
        }
        return -1;
    }
}
