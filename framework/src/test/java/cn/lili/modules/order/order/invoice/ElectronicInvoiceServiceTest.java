package cn.lili.modules.order.order.invoice;

import cn.hutool.json.JSONUtil;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.Receipt;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.enums.ReceiptStatusEnum;
import cn.lili.modules.order.order.mapper.OrderItemMapper;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.mapper.ReceiptMapper;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.ElectronicInvoiceSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.math.BigDecimal;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 百望云电子发票签名规则与业务编排单元测试。
 * 覆盖官方标准密码/签名向量、开票金额分摊、状态转换校验以及查询结果回填逻辑。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
class ElectronicInvoiceServiceTest {

    private ReceiptMapper receiptMapper;
    private OrderMapper orderMapper;
    private OrderItemMapper orderItemMapper;
    private SettingService settingService;
    private BaiwangInvoiceClient baiwangInvoiceClient;
    private ElectronicInvoiceServiceImpl service;

    @BeforeEach
    void setUp() {
        receiptMapper = mock(ReceiptMapper.class);
        orderMapper = mock(OrderMapper.class);
        orderItemMapper = mock(OrderItemMapper.class);
        settingService = mock(SettingService.class);
        baiwangInvoiceClient = mock(BaiwangInvoiceClient.class);
        service = new ElectronicInvoiceServiceImpl(
                receiptMapper, orderMapper, orderItemMapper, settingService, baiwangInvoiceClient);
    }

    /**
     * 验证密码加密结果与百望官方培训文档标准向量完全一致。
     */
    @Test
    void encryptPasswordShouldMatchBaiwangOfficialVector() {
        String encrypted = BaiwangInvoiceSignUtil.encryptPassword("Aa2345678@", "521c0eea19f04367ad20a3be12c9b4bc");
        assertEquals("b9e8619e5feb611058d42b454f7c42d09d050048", encrypted);
    }

    /**
     * 验证请求签名结果与百望官方培训文档标准向量完全一致。
     */
    @Test
    void signRequestShouldMatchBaiwangOfficialVector() {
        Map<String, String> params = new HashMap<>();
        params.put("method", "baiwang.s.outputinvoice.invoice");
        params.put("version", "6.0");
        params.put("appKey", "1002948");
        params.put("format", "json");
        params.put("timestamp", "1718441526000");
        params.put("token", "582f166f-f245-4cde-bbef-764bea18f975");
        params.put("type", "sync");

        String body = "{\"orderNo\":\"2024061801\",\"orderDateTime\":\"2024-06-18 14:35:30\",\"invoiceTerminalCode\":\"\",\"taxNo\":\"338888888888SMB\",\"sellerName\":\"\",\"sellerAddress\":\"\",\"sellerPhone\":\"\",\"sellerBankName\":\"\",\"sellerBankNumber\":\"\",\"drawer\":\"\",\"payee\":\"\",\"checker\":\"\",\"buyerTaxNo\":\"\",\"buyerName\":\"张三\",\"buyerAddress\":\"\",\"buyerTelephone\":\"\",\"buyerBankName\":\"\",\"buyerBankNumber\":\"\",\"invoiceType\":\"1\",\"invoiceTypeCode\":\"02\",\"invoiceSpecialMark\":\"\",\"remarks\":\"\",\"priceTaxMark\":\"1\",\"invoiceListMark\":\"\",\"naturalMark\":\"1\",\"pushEmail\":\"\",\"pushPhone\":\"\",\"callBackUrl\":\"\",\"redInfoNo\":\"\",\"originalInvoiceCode\":\"\",\"originalInvoiceNo\":\"\",\"originalDigitInvoiceNo\":\"\",\"redInvoiceLabel\":\"\",\"customField1\":\"\",\"customField2\":\"\",\"customField3\":\"\",\"invoiceDetailList\":[{\"goodsName\":\"旅游服务\",\"goodsPersonalCode\":\"\",\"goodsCode\":\"3070301000000000000\",\"goodsQuantity\":\"1\",\"goodsPrice\":\"100\",\"goodsTaxRate\":\"0.01\",\"goodsTotalPriceTax\":\"\",\"goodsTotalPrice\":\"\",\"goodsTotalTax\":\"\",\"goodsSpecification\":\"\",\"goodsUnit\":\"\",\"invoiceLineNature\":\"\",\"deductibleAmount\":\"\",\"freeTaxMark\":\"\",\"preferentialMark\":\"\",\"vatSpecialManagement\":\"\",\"detailCustomField1\":\"\",\"detailCustomField2\":\"\",\"detailCustomField3\":\"\",\"detailCustomField4\":\"\",\"detailCustomField5\":\"\"}]}";
        String sign = BaiwangInvoiceSignUtil.signRequest(params, "223998c6-5b76-4724-b5c9-666ff4215b45", body);
        assertEquals("FF51318459320F6D4026336649002892", sign);
    }

    /**
     * 验证开具蓝票时会按含税实付金额构造明细并将状态更新为开票中。
     */
    @Test
    @SuppressWarnings("unchecked")
    void issueElectronicInvoiceShouldSubmitAndMarkInvoicing() {
        mockEnabledSetting();
        Receipt receipt = buildReceipt("R1", "O20261203001", ReceiptStatusEnum.UNINVOICED.getCode(), new BigDecimal("113.00"));
        Order order = new Order();
        order.setSn("O20261203001");
        order.setOrderStatus(OrderStatusEnum.COMPLETED.name());
        order.setCreateTime(new Date());

        OrderItem item = new OrderItem();
        item.setGoodsName("测试商品");
        item.setNum(2);
        item.setFlowPrice(new BigDecimal("113.00"));

        when(receiptMapper.selectById("R1")).thenReturn(receipt);
        when(orderMapper.selectOne(any())).thenReturn(order);
        when(orderItemMapper.selectList(any())).thenReturn(List.of(item));
        when(baiwangInvoiceClient.issueInvoice(any(), any())).thenReturn("SN202612030001");

        Receipt result = service.issueElectronicInvoice("R1");

        assertEquals(ReceiptStatusEnum.INVOICING.getCode(), result.getReceiptStatus());
        assertEquals("SN202612030001", result.getSerialNo());
        assertEquals("O20261203001", result.getInvoiceOrderNo());

        ArgumentCaptor<Map<String, Object>> payloadCaptor = ArgumentCaptor.forClass(Map.class);
        verify(baiwangInvoiceClient).issueInvoice(any(), payloadCaptor.capture());
        List<Map<String, Object>> details = (List<Map<String, Object>>) payloadCaptor.getValue().get("invoiceDetailList");
        assertEquals(1, details.size());
        assertEquals("113.00", details.get(0).get("goodsTotalPriceTax"));
        assertEquals("100.00", details.get(0).get("goodsTotalPrice"));
        assertEquals("13.00", details.get(0).get("goodsTotalTax"));
        assertEquals("56.5", details.get(0).get("goodsPrice"));
    }

    /**
     * 验证增值税专用发票缺少纳税人识别号时阻止开具。
     */
    @Test
    void issueVatSpecialWithoutTaxpayerIdShouldFail() {
        mockEnabledSetting();
        Receipt receipt = buildReceipt("R2", "O20261203002", ReceiptStatusEnum.UNINVOICED.getCode(), new BigDecimal("100.00"));
        receipt.setReceiptType("增值税专用发票");
        receipt.setTaxpayerId("");

        Order order = new Order();
        order.setSn("O20261203002");
        order.setOrderStatus(OrderStatusEnum.COMPLETED.name());

        when(receiptMapper.selectById("R2")).thenReturn(receipt);
        when(orderMapper.selectOne(any())).thenReturn(order);
        when(orderItemMapper.selectList(any())).thenReturn(List.of());

        assertThrows(ServiceException.class, () -> service.issueElectronicInvoice("R2"));
    }

    /**
     * 验证未完成订单（如仅已发货）不允许发起电子开票。
     */
    @Test
    void issueShouldRejectNonCompletedOrder() {
        mockEnabledSetting();
        Receipt receipt = buildReceipt("R2B", "O20261203002B", ReceiptStatusEnum.UNINVOICED.getCode(), new BigDecimal("100.00"));
        Order order = new Order();
        order.setSn("O20261203002B");
        order.setOrderStatus(OrderStatusEnum.DELIVERED.name());

        when(receiptMapper.selectById("R2B")).thenReturn(receipt);
        when(orderMapper.selectOne(any())).thenReturn(order);

        assertThrows(ServiceException.class, () -> service.issueElectronicInvoice("R2B"));
    }

    /**
     * 验证同步结果成功（01）与失败（02）时的状态与字段回填。
     */
    @Test
    void syncElectronicInvoiceResultShouldUpdateSuccessAndFailure() {
        mockEnabledSetting();
        Receipt receipt = buildReceipt("R3", "O20261203003", ReceiptStatusEnum.INVOICING.getCode(), new BigDecimal("50.00"));
        receipt.setSerialNo("SN003");
        when(receiptMapper.selectById("R3")).thenReturn(receipt);

        BaiwangInvoiceQueryResult successResp = new BaiwangInvoiceQueryResult();
        successResp.setStatus("01");
        successResp.setPdfUrl("https://example.com/invoice.pdf");
        successResp.setDigitInvoiceNo("26332000000012345678");
        when(baiwangInvoiceClient.queryInvoice(any(), eq("SN003"), any())).thenReturn(successResp);

        Receipt synced = service.syncElectronicInvoiceResult("R3");
        assertEquals(ReceiptStatusEnum.INVOICED.getCode(), synced.getReceiptStatus());
        assertEquals("https://example.com/invoice.pdf", synced.getInvoiceAddress());
        assertEquals("26332000000012345678", synced.getDigitInvoiceNo());

        BaiwangInvoiceQueryResult failedResp = new BaiwangInvoiceQueryResult();
        failedResp.setStatus("02");
        failedResp.setErrorMessage("[70031]当前操作需登录电子税局");
        when(baiwangInvoiceClient.queryInvoice(any(), eq("SN003"), any())).thenReturn(failedResp);

        Receipt failed = service.syncElectronicInvoiceResult("R3");
        assertEquals(ReceiptStatusEnum.FAILED.getCode(), failed.getReceiptStatus());
        assertEquals("[70031]当前操作需登录电子税局", failed.getFailReason());
    }

    /**
     * 验证快捷冲红仅允许已开票状态执行，成功后回填红票流水号并切换状态为已冲红。
     */
    @Test
    void fastRedShouldRequireInvoicedStatusAndMarkRedFlushed() {
        mockEnabledSetting();
        Receipt uninvoiced = buildReceipt("R4", "O20261203004", ReceiptStatusEnum.UNINVOICED.getCode(), new BigDecimal("88.00"));
        when(receiptMapper.selectById("R4")).thenReturn(uninvoiced);
        assertThrows(ServiceException.class, () -> service.fastRedElectronicInvoice("R4", "1"));

        Receipt invoiced = buildReceipt("R5", "O20261203005", ReceiptStatusEnum.INVOICED.getCode(), new BigDecimal("88.00"));
        invoiced.setSerialNo("SN005");
        invoiced.setDigitInvoiceNo("26332000000088888888");
        when(receiptMapper.selectById("R5")).thenReturn(invoiced);

        BaiwangFastRedResult redResult = new BaiwangFastRedResult();
        redResult.setSerialNo("REDSN005");
        redResult.setOrderNo("RED_O20261203005");
        when(baiwangInvoiceClient.fastRedInvoice(any(), any())).thenReturn(redResult);

        Receipt flushed = service.fastRedElectronicInvoice("R5", "1");
        assertEquals(ReceiptStatusEnum.RED_FLUSHED.getCode(), flushed.getReceiptStatus());
        assertEquals("REDSN005", flushed.getRedSerialNo());
        assertEquals("RED_O20261203005", flushed.getRedOrderNo());
    }

    /**
     * 验证电子开票主体模式：PLATFORM 模式拒绝商家端操作，STORE 模式放行并返回脱敏模式配置。
     */
    @Test
    void issuerModeShouldControlStoreOperationPermission() {
        mockEnabledSettingWithMode("PLATFORM");
        Map<String, Object> platformMode = service.getElectronicInvoiceMode();
        assertEquals(true, platformMode.get("enabled"));
        assertEquals("PLATFORM", platformMode.get("issuerMode"));
        assertThrows(ServiceException.class, () -> service.assertStoreCanOperateElectronicInvoice());

        mockEnabledSettingWithMode("STORE");
        Map<String, Object> storeMode = service.getElectronicInvoiceMode();
        assertEquals("STORE", storeMode.get("issuerMode"));
        service.assertStoreCanOperateElectronicInvoice();
    }

    /**
     * 验证定时任务批量同步开票中记录时，单条查询失败不会中断其余记录的同步。
     */
    @Test
    void syncPendingElectronicInvoicesShouldIsolateSingleFailure() {
        mockEnabledSetting();
        Receipt r1 = buildReceipt("R10", "O10", ReceiptStatusEnum.INVOICING.getCode(), new BigDecimal("10.00"));
        r1.setSerialNo("SN10");
        Receipt r2 = buildReceipt("R11", "O11", ReceiptStatusEnum.INVOICING.getCode(), new BigDecimal("20.00"));
        r2.setSerialNo("SN11");

        when(receiptMapper.selectList(any())).thenReturn(List.of(r1, r2));
        when(receiptMapper.selectById("R10")).thenReturn(r1);
        when(receiptMapper.selectById("R11")).thenReturn(r2);
        when(baiwangInvoiceClient.queryInvoice(any(), eq("SN10"), any()))
                .thenThrow(new ServiceException("网络超时"));
        BaiwangInvoiceQueryResult ok = new BaiwangInvoiceQueryResult();
        ok.setStatus("01");
        ok.setPdfUrl("https://example.com/r11.pdf");
        ok.setDigitInvoiceNo("26330000000000000011");
        when(baiwangInvoiceClient.queryInvoice(any(), eq("SN11"), any())).thenReturn(ok);

        int count = service.syncPendingElectronicInvoices();
        assertEquals(1, count);
        assertEquals(ReceiptStatusEnum.INVOICED.getCode(), r2.getReceiptStatus());
        assertEquals("https://example.com/r11.pdf", r2.getInvoiceAddress());
    }

    /**
     * 模拟已启用的百望电子发票系统配置（默认商家电子开票模式）。
     */
    private void mockEnabledSetting() {
        mockEnabledSettingWithMode("STORE");
    }

    /**
     * 按指定开票主体模式模拟已启用的百望电子发票系统配置。
     *
     * @param issuerMode 开票主体模式：STORE 或 PLATFORM
     */
    private void mockEnabledSettingWithMode(String issuerMode) {
        ElectronicInvoiceSetting config = new ElectronicInvoiceSetting();
        config.setEnabled(true);
        config.setIssuerMode(issuerMode);
        config.setGatewayUrl("https://sandbox-openapi.baiwang.com/router/rest");
        config.setAppKey("1002948");
        config.setAppSecret("223998c6-5b76-4724-b5c9-666ff4215b45");
        config.setUsername("admin_3sylog6ryv8cs");
        config.setPassword("Aa2345678@");
        config.setUserSalt("521c0eea19f04367ad20a3be12c9b4bc");
        config.setTaxNo("338888888888SMB");
        config.setDefaultTaxRate("0.13");
        Setting setting = new Setting();
        setting.setId(SettingEnum.ELECTRONIC_INVOICE_SETTING.name());
        setting.setSettingValue(JSONUtil.toJsonStr(config));
        when(settingService.get(SettingEnum.ELECTRONIC_INVOICE_SETTING.name())).thenReturn(setting);
    }

    /**
     * 构造测试用发票实体。
     *
     * @param id      主键
     * @param orderSn 订单编号
     * @param status  状态
     * @param price   金额
     * @return 发票实体
     */
    private Receipt buildReceipt(String id, String orderSn, int status, BigDecimal price) {
        Receipt receipt = new Receipt();
        receipt.setId(id);
        receipt.setOrderSn(orderSn);
        receipt.setReceiptTitle("张三");
        receipt.setReceiptType("电子普通发票");
        receipt.setReceiptPrice(price);
        receipt.setReceiptStatus(status);
        return receipt;
    }
}
