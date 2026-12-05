package cn.lili.modules.order.order.invoice;

import cn.hutool.core.date.DateUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.Receipt;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.enums.ReceiptInvoiceTypeEnum;
import cn.lili.modules.order.order.entity.enums.ReceiptStatusEnum;
import cn.lili.modules.order.order.mapper.OrderItemMapper;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.mapper.ReceiptMapper;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.ElectronicInvoiceSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Date;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * 电子发票业务编排服务实现。
 * 负责读取平台统一电子发票配置、校验发票/订单状态、按实付金额构造百望含税开票报文、
 * 以及同步开票结果和快捷冲红状态回填。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class ElectronicInvoiceServiceImpl implements ElectronicInvoiceService {

    /** 蓝票类型标识 */
    private static final String INVOICE_TYPE_BLUE = "1";
    /** 数电专票种类编码 */
    private static final String INVOICE_TYPE_CODE_SPECIAL = "01";
    /** 数电普票种类编码 */
    private static final String INVOICE_TYPE_CODE_ORDINARY = "02";
    /** 单价含税标识：含税 */
    private static final String PRICE_TAX_MARK_INCLUDED = "1";
    /** 百望状态：开票中 */
    private static final String BW_STATUS_INVOICING = "00";
    /** 百望状态：开票完成 */
    private static final String BW_STATUS_SUCCESS = "01";
    /** 百望状态：开票失败 */
    private static final String BW_STATUS_FAILED = "02";
    /** 百望状态：发票已作废 */
    private static final String BW_STATUS_INVALID = "03";

    /** 定时任务单次最多同步的待查询发票数量（受百望 QPS 限流保护） */
    private static final int SYNC_BATCH_LIMIT = 50;

    /** 电子开票主体模式：商家电子开票 */
    public static final String ISSUER_MODE_STORE = "STORE";
    /** 电子开票主体模式：平台电子开票 */
    public static final String ISSUER_MODE_PLATFORM = "PLATFORM";

    /** 发票数据访问层 */
    private final ReceiptMapper receiptMapper;
    /** 订单数据访问层 */
    private final OrderMapper orderMapper;
    /** 子订单明细数据访问层 */
    private final OrderItemMapper orderItemMapper;
    /** 系统设置服务 */
    private final SettingService settingService;
    /** 百望 HTTP 客户端 */
    private final BaiwangInvoiceClient baiwangInvoiceClient;

    @Override
    public Map<String, Object> getElectronicInvoiceMode() {
        ElectronicInvoiceSetting config = readSettingOrDefault();
        Map<String, Object> result = new LinkedHashMap<>();
        result.put("enabled", Boolean.TRUE.equals(config.getEnabled()));
        result.put("issuerMode", normalizeIssuerMode(config.getIssuerMode()));
        return result;
    }

    @Override
    public void assertStoreCanOperateElectronicInvoice() {
        ElectronicInvoiceSetting config = requireEnabledSetting();
        if (ISSUER_MODE_PLATFORM.equals(normalizeIssuerMode(config.getIssuerMode()))) {
            throw new ServiceException("当前系统已配置为平台电子开票，商家端暂不支持电子开票操作");
        }
    }

    @Override
    public Receipt issueElectronicInvoice(String receiptId) {
        ElectronicInvoiceSetting setting = requireEnabledSetting();
        Receipt receipt = requireReceipt(receiptId);
        Integer status = receipt.getReceiptStatus();
        if (Integer.valueOf(ReceiptStatusEnum.INVOICED.getCode()).equals(status)) {
            throw new ServiceException("该发票已开具完成，请勿重复开票");
        }
        if (Integer.valueOf(ReceiptStatusEnum.INVOICING.getCode()).equals(status)) {
            throw new ServiceException("该发票正在开具中，请等待系统定时任务自动同步结果");
        }
        if (Integer.valueOf(ReceiptStatusEnum.FAILED.getCode()).equals(status)
                && CharSequenceUtil.isNotBlank(receipt.getSerialNo())) {
            throw new ServiceException("该发票上次开具失败，请使用「重试开票」继续提交");
        }
        if (Integer.valueOf(ReceiptStatusEnum.RED_FLUSHED.getCode()).equals(status)) {
            throw new ServiceException("该发票已冲红，不能重复开具");
        }

        Order order = requireOrderForInvoicing(receipt.getOrderSn());
        List<OrderItem> orderItems = orderItemMapper.selectList(
                new LambdaQueryWrapper<OrderItem>().eq(OrderItem::getOrderSn, receipt.getOrderSn()));

        String invoiceOrderNo = CharSequenceUtil.isNotBlank(receipt.getInvoiceOrderNo())
                ? receipt.getInvoiceOrderNo()
                : receipt.getOrderSn();
        Map<String, Object> payload = buildIssuePayload(setting, receipt, order, orderItems, invoiceOrderNo);

        String serialNo = baiwangInvoiceClient.issueInvoice(setting, payload);
        receipt.setSerialNo(serialNo);
        receipt.setInvoiceOrderNo(invoiceOrderNo);
        receipt.setReceiptStatus(ReceiptStatusEnum.INVOICING.getCode());
        receipt.setFailReason("");
        receiptMapper.updateById(receipt);
        return receipt;
    }

    @Override
    public Receipt syncElectronicInvoiceResult(String receiptId) {
        ElectronicInvoiceSetting setting = requireEnabledSetting();
        Receipt receipt = requireReceipt(receiptId);

        if (Integer.valueOf(ReceiptStatusEnum.RED_FLUSHED.getCode()).equals(receipt.getReceiptStatus())
                && (CharSequenceUtil.isNotBlank(receipt.getRedSerialNo())
                || CharSequenceUtil.isNotBlank(receipt.getRedOrderNo()))) {
            BaiwangInvoiceQueryResult redResult = baiwangInvoiceClient.queryInvoice(
                    setting, receipt.getRedSerialNo(), receipt.getRedOrderNo());
            if (redResult != null) {
                boolean changed = false;
                if (CharSequenceUtil.isNotBlank(redResult.getSerialNo())
                        && CharSequenceUtil.isBlank(receipt.getRedSerialNo())) {
                    receipt.setRedSerialNo(redResult.getSerialNo());
                    changed = true;
                }
                if (CharSequenceUtil.isNotBlank(redResult.getPdfUrl())) {
                    receipt.setRedPdfUrl(redResult.getPdfUrl());
                    changed = true;
                }
                if (changed) {
                    receiptMapper.updateById(receipt);
                }
            }
            return receipt;
        }

        if (CharSequenceUtil.isBlank(receipt.getSerialNo()) && CharSequenceUtil.isBlank(receipt.getInvoiceOrderNo())) {
            throw new ServiceException("该发票尚未通过百望提交电子开票申请");
        }
        BaiwangInvoiceQueryResult queryResult = baiwangInvoiceClient.queryInvoice(
                setting, receipt.getSerialNo(), receipt.getInvoiceOrderNo());
        if (queryResult == null) {
            throw new ServiceException("百望暂未查询到该发票记录，请稍后再试");
        }
        applyQueryResult(receipt, queryResult);
        receiptMapper.updateById(receipt);
        return receipt;
    }

    @Override
    public int syncPendingElectronicInvoices() {
        ElectronicInvoiceSetting config = readSettingOrDefault();
        if (!Boolean.TRUE.equals(config.getEnabled())) {
            return 0;
        }
        List<Receipt> pendingList = receiptMapper.selectList(
                new LambdaQueryWrapper<Receipt>()
                        .and(w -> w.eq(Receipt::getReceiptStatus, ReceiptStatusEnum.INVOICING.getCode())
                                .or(red -> red.eq(Receipt::getReceiptStatus, ReceiptStatusEnum.RED_FLUSHED.getCode())
                                        .and(idCond -> idCond.isNotNull(Receipt::getRedSerialNo).ne(Receipt::getRedSerialNo, "")
                                                .or(o -> o.isNotNull(Receipt::getRedOrderNo).ne(Receipt::getRedOrderNo, "")))
                                        .and(url -> url.isNull(Receipt::getRedPdfUrl).or().eq(Receipt::getRedPdfUrl, ""))))
                        .last("LIMIT " + SYNC_BATCH_LIMIT));
        if (pendingList == null || pendingList.isEmpty()) {
            return 0;
        }
        int processed = 0;
        for (Receipt item : pendingList) {
            try {
                syncElectronicInvoiceResult(item.getId());
                processed++;
            } catch (RuntimeException e) {
                log.warn("定时同步百望电子发票结果失败，receiptId={}, orderSn={}, reason={}",
                        item.getId(), item.getOrderSn(), e.getMessage());
            }
        }
        return processed;
    }

    @Override
    public Receipt retryElectronicInvoice(String receiptId) {
        ElectronicInvoiceSetting setting = requireEnabledSetting();
        Receipt receipt = requireReceipt(receiptId);
        if (!Integer.valueOf(ReceiptStatusEnum.FAILED.getCode()).equals(receipt.getReceiptStatus())) {
            throw new ServiceException("仅开票失败状态的发票支持重推开具");
        }
        if (CharSequenceUtil.isBlank(receipt.getSerialNo()) && CharSequenceUtil.isBlank(receipt.getInvoiceOrderNo())) {
            throw new ServiceException("缺少百望申请流水号或开票单号，无法重推开具");
        }
        String newSerialNo = baiwangInvoiceClient.retryInvoice(setting, receipt.getSerialNo(), receipt.getInvoiceOrderNo());
        receipt.setSerialNo(newSerialNo);
        receipt.setReceiptStatus(ReceiptStatusEnum.INVOICING.getCode());
        receipt.setFailReason("");
        receiptMapper.updateById(receipt);
        return receipt;
    }

    @Override
    public Receipt fastRedElectronicInvoice(String receiptId, String redInvoiceLabel) {
        ElectronicInvoiceSetting setting = requireEnabledSetting();
        Receipt receipt = requireReceipt(receiptId);
        if (!Integer.valueOf(ReceiptStatusEnum.INVOICED.getCode()).equals(receipt.getReceiptStatus())) {
            throw new ServiceException("仅已开票状态的电子发票支持快捷冲红");
        }
        if (CharSequenceUtil.isBlank(receipt.getSerialNo()) && CharSequenceUtil.isBlank(receipt.getDigitInvoiceNo())) {
            throw new ServiceException("该发票非百望电子发票或缺少蓝票流水号，不支持百望快捷冲红");
        }

        String redOrderNo = "RED_" + receipt.getOrderSn();
        Map<String, Object> payload = new LinkedHashMap<>();
        payload.put("taxNo", setting.getTaxNo());
        payload.put("orderNo", redOrderNo);
        if (CharSequenceUtil.isNotBlank(setting.getInvoiceTerminalCode())) {
            payload.put("invoiceTerminalCode", setting.getInvoiceTerminalCode());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getSerialNo())) {
            payload.put("originalSerialNo", receipt.getSerialNo());
        } else if (CharSequenceUtil.isNotBlank(receipt.getInvoiceOrderNo())) {
            payload.put("originalOrderNo", receipt.getInvoiceOrderNo());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getDigitInvoiceNo())) {
            payload.put("originalDigitInvoiceNo", receipt.getDigitInvoiceNo());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getInvoiceCode())) {
            payload.put("originalInvoiceCode", receipt.getInvoiceCode());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getInvoiceNo())) {
            payload.put("originalInvoiceNo", receipt.getInvoiceNo());
        }
        payload.put("invoiceTypeCode", resolveInvoiceTypeCode(receipt.getReceiptType()));
        payload.put("fastIssueRedType", "1");
        payload.put("redInvoiceLabel", normalizeRedReason(redInvoiceLabel));
        payload.put("entryIdentity", "01");
        if (CharSequenceUtil.isNotBlank(receipt.getReceiptEmail())) {
            payload.put("pushEmail", receipt.getReceiptEmail().trim());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getReceiptPhone())) {
            payload.put("pushPhone", receipt.getReceiptPhone().trim());
        }

        BaiwangFastRedResult redResult = baiwangInvoiceClient.fastRedInvoice(setting, payload);
        receipt.setRedSerialNo(redResult.getSerialNo());
        receipt.setRedOrderNo(CharSequenceUtil.blankToDefault(redResult.getOrderNo(), redOrderNo));
        receipt.setReceiptStatus(ReceiptStatusEnum.RED_FLUSHED.getCode());
        receipt.setFailReason("");
        receiptMapper.updateById(receipt);
        return receipt;
    }

    /**
     * 读取电子发票配置，未配置时返回默认值。
     *
     * @return 电子发票配置
     */
    private ElectronicInvoiceSetting readSettingOrDefault() {
        Setting setting = settingService.get(SettingEnum.ELECTRONIC_INVOICE_SETTING.name());
        if (setting == null || CharSequenceUtil.isBlank(setting.getSettingValue())) {
            return new ElectronicInvoiceSetting();
        }
        return JSONUtil.toBean(setting.getSettingValue(), ElectronicInvoiceSetting.class);
    }

    /**
     * 规范化电子开票主体模式，空值或未知值默认归为 STORE。
     *
     * @param issuerMode 原始模式值
     * @return STORE 或 PLATFORM
     */
    private String normalizeIssuerMode(String issuerMode) {
        return ISSUER_MODE_PLATFORM.equalsIgnoreCase(CharSequenceUtil.trimToEmpty(issuerMode))
                ? ISSUER_MODE_PLATFORM
                : ISSUER_MODE_STORE;
    }

    /**
     * 读取并校验已启用的百望电子发票系统设置。
     *
     * @return 已启用的电子发票配置
     */
    private ElectronicInvoiceSetting requireEnabledSetting() {
        Setting setting = settingService.get(SettingEnum.ELECTRONIC_INVOICE_SETTING.name());
        if (setting == null || CharSequenceUtil.isBlank(setting.getSettingValue())) {
            throw new ServiceException("请先在系统设置中配置并开启百望电子发票");
        }
        ElectronicInvoiceSetting config = JSONUtil.toBean(setting.getSettingValue(), ElectronicInvoiceSetting.class);
        if (!Boolean.TRUE.equals(config.getEnabled())) {
            throw new ServiceException("百望电子发票功能未开启，请先在系统设置中开启");
        }
        if (CharSequenceUtil.isBlank(config.getAppKey())
                || CharSequenceUtil.isBlank(config.getAppSecret())
                || CharSequenceUtil.isBlank(config.getTaxNo())) {
            throw new ServiceException("百望电子发票配置不完整，请检查 appKey、appSecret 与销方税号");
        }
        return config;
    }

    /**
     * 查询发票记录，不存在时抛出异常。
     *
     * @param receiptId 发票ID
     * @return 发票实体
     */
    private Receipt requireReceipt(String receiptId) {
        Receipt receipt = receiptMapper.selectById(receiptId);
        if (receipt == null) {
            throw new ServiceException(ResultCode.USER_RECEIPT_NOT_EXIST);
        }
        return receipt;
    }

    /**
     * 查询关联订单并校验订单状态是否允许开票（仅已完成订单允许开票，避免发货途中退款引发红冲）。
     *
     * @param orderSn 订单编号
     * @return 订单实体
     */
    private Order requireOrderForInvoicing(String orderSn) {
        Order order = orderMapper.selectOne(new LambdaQueryWrapper<Order>().eq(Order::getSn, orderSn));
        if (order == null) {
            throw new ServiceException("关联订单不存在，无法开具电子发票");
        }
        if (!OrderStatusEnum.COMPLETED.name().equals(order.getOrderStatus())) {
            throw new ServiceException("仅已完成的订单支持开具电子发票");
        }
        return order;
    }

    /**
     * 构造百望发票开具请求报文（baiwang.s.outputinvoice.invoice）。
     *
     * @param setting        电子发票配置
     * @param receipt        发票实体
     * @param order          订单实体
     * @param orderItems     订单商品明细
     * @param invoiceOrderNo 提交百望的开票单号
     * @return 开票请求报文 Map
     */
    private Map<String, Object> buildIssuePayload(ElectronicInvoiceSetting setting,
                                                  Receipt receipt,
                                                  Order order,
                                                  List<OrderItem> orderItems,
                                                  String invoiceOrderNo) {
        String invoiceTypeCode = resolveInvoiceTypeCode(receipt.getReceiptType());
        String buyerName = resolveBuyerName(receipt);
        String buyerTaxNo = CharSequenceUtil.trimToEmpty(receipt.getTaxpayerId());
        if (INVOICE_TYPE_CODE_SPECIAL.equals(invoiceTypeCode) && CharSequenceUtil.isBlank(buyerTaxNo)) {
            throw new ServiceException("开具增值税专用发票必须填写购方纳税人识别号");
        }

        Map<String, Object> payload = new LinkedHashMap<>();
        payload.put("orderNo", invoiceOrderNo);
        Date orderDate = order.getCreateTime() != null ? order.getCreateTime() : new Date();
        payload.put("orderDateTime", DateUtil.formatDateTime(orderDate));
        payload.put("taxNo", setting.getTaxNo());
        if (CharSequenceUtil.isNotBlank(setting.getInvoiceTerminalCode())) {
            payload.put("invoiceTerminalCode", setting.getInvoiceTerminalCode());
        }
        if (CharSequenceUtil.isNotBlank(setting.getDrawer())) {
            payload.put("drawer", setting.getDrawer());
        }
        payload.put("buyerName", buyerName);
        if (CharSequenceUtil.isNotBlank(buyerTaxNo)) {
            payload.put("buyerTaxNo", buyerTaxNo);
        }
        if (CharSequenceUtil.isNotBlank(receipt.getCompanyAddress())) {
            payload.put("buyerAddress", receipt.getCompanyAddress().trim());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getCompanyPhone())) {
            payload.put("buyerTelephone", receipt.getCompanyPhone().trim());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getBankName())) {
            payload.put("buyerBankName", receipt.getBankName().trim());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getBankAccount())) {
            payload.put("buyerBankNumber", receipt.getBankAccount().trim());
        }
        // 数电普票且无购方税号时标记自然人标志为 1，企业或专票标记为 0
        payload.put("naturalMark", (INVOICE_TYPE_CODE_ORDINARY.equals(invoiceTypeCode) && CharSequenceUtil.isBlank(buyerTaxNo)) ? "1" : "0");
        payload.put("invoiceType", INVOICE_TYPE_BLUE);
        payload.put("invoiceTypeCode", invoiceTypeCode);
        payload.put("invoiceSpecialMark", "00");
        payload.put("priceTaxMark", PRICE_TAX_MARK_INCLUDED);
        if (CharSequenceUtil.isNotBlank(receipt.getReceiptEmail())) {
            payload.put("pushEmail", receipt.getReceiptEmail().trim());
        }
        if (CharSequenceUtil.isNotBlank(receipt.getReceiptPhone())) {
            payload.put("pushPhone", receipt.getReceiptPhone().trim());
        }
        payload.put("bizOrderNo", receipt.getOrderSn());
        payload.put("invoiceDetailList", buildInvoiceDetails(setting, receipt, orderItems));
        return payload;
    }

    /**
     * 构造含税开票明细列表；优先使用子订单实付金额逐行开具，若明细合计与发票金额存在尾差或缺失则汇总为单行，
     * 保证开票明细总金额与 receiptPrice 严格一致。
     *
     * @param setting    电子发票配置
     * @param receipt    发票实体
     * @param orderItems 子订单明细
     * @return 百望 invoiceDetailList 列表
     */
    private List<Map<String, Object>> buildInvoiceDetails(ElectronicInvoiceSetting setting,
                                                          Receipt receipt,
                                                          List<OrderItem> orderItems) {
        BigDecimal targetTotal = receipt.getReceiptPrice();
        if (targetTotal == null || targetTotal.compareTo(BigDecimal.ZERO) <= 0) {
            throw new ServiceException("发票金额必须大于 0");
        }
        String taxRate = CharSequenceUtil.blankToDefault(setting.getDefaultTaxRate(), "0.13");
        String defaultGoodsCode = CharSequenceUtil.trimToEmpty(setting.getDefaultGoodsCode());

        List<Map<String, Object>> details = new ArrayList<>();
        if (orderItems != null && !orderItems.isEmpty()) {
            BigDecimal sumFlow = BigDecimal.ZERO;
            boolean allValid = true;
            for (OrderItem item : orderItems) {
                BigDecimal amount = item.getFlowPrice() != null ? item.getFlowPrice() : item.getSubTotal();
                if (amount == null || amount.compareTo(BigDecimal.ZERO) <= 0
                        || item.getNum() == null || item.getNum() <= 0) {
                    allValid = false;
                    break;
                }
                sumFlow = sumFlow.add(amount);
            }
            if (allValid && sumFlow.setScale(2, RoundingMode.HALF_UP)
                    .compareTo(targetTotal.setScale(2, RoundingMode.HALF_UP)) == 0) {
                for (OrderItem item : orderItems) {
                    BigDecimal lineTotal = (item.getFlowPrice() != null ? item.getFlowPrice() : item.getSubTotal())
                            .setScale(2, RoundingMode.HALF_UP);
                    BigDecimal quantity = BigDecimal.valueOf(item.getNum());
                    details.add(buildDetailLine(
                            truncateGoodsName(item.getGoodsName()),
                            quantity,
                            lineTotal,
                            taxRate,
                            defaultGoodsCode));
                }
                return details;
            }
        }

        // 兜底汇总行（存在运费、优惠分摊尾差或无明细时按发票总额单行开具）
        String fallbackName = CharSequenceUtil.isNotBlank(receipt.getReceiptContent())
                ? receipt.getReceiptContent()
                : (orderItems != null && !orderItems.isEmpty() ? orderItems.get(0).getGoodsName() : "商品明细");
        details.add(buildDetailLine(
                truncateGoodsName(fallbackName),
                BigDecimal.ONE,
                targetTotal.setScale(2, RoundingMode.HALF_UP),
                taxRate,
                defaultGoodsCode));
        return details;
    }

    /**
     * 组装单行含税开票明细，自动按税率反算不含税金额与税额（两位小数），避免百望端二次计算产生尾差。
     *
     * @param goodsName 商品名称
     * @param quantity  数量
     * @param totalTaxIncluded 含税总金额（元，保留两位小数）
     * @param taxRate   税率字符串（如 0.13）
     * @param goodsCode 税收分类编码（可选）
     * @return 单行明细 Map
     */
    private Map<String, Object> buildDetailLine(String goodsName,
                                                BigDecimal quantity,
                                                BigDecimal totalTaxIncluded,
                                                String taxRate,
                                                String goodsCode) {
        BigDecimal rate = new BigDecimal(taxRate);
        BigDecimal divisor = BigDecimal.ONE.add(rate);
        BigDecimal totalWithoutTax = totalTaxIncluded.divide(divisor, 2, RoundingMode.HALF_UP);
        BigDecimal totalTax = totalTaxIncluded.subtract(totalWithoutTax).setScale(2, RoundingMode.HALF_UP);
        BigDecimal unitPriceTaxIncluded = totalTaxIncluded.divide(quantity, 8, RoundingMode.HALF_UP).stripTrailingZeros();

        Map<String, Object> line = new LinkedHashMap<>();
        line.put("goodsName", goodsName);
        if (CharSequenceUtil.isNotBlank(goodsCode)) {
            line.put("goodsCode", goodsCode);
        }
        line.put("goodsQuantity", quantity.stripTrailingZeros().toPlainString());
        line.put("goodsPrice", unitPriceTaxIncluded.toPlainString());
        line.put("goodsTaxRate", taxRate);
        line.put("goodsTotalPriceTax", totalTaxIncluded.toPlainString());
        line.put("goodsTotalPrice", totalWithoutTax.toPlainString());
        line.put("goodsTotalTax", totalTax.toPlainString());
        line.put("invoiceLineNature", "0");
        return line;
    }

    /**
     * 将百望开票查询结果映射回本地 Receipt 实体。
     *
     * @param receipt     本地发票实体
     * @param queryResult 百望查询结果
     */
    private void applyQueryResult(Receipt receipt, BaiwangInvoiceQueryResult queryResult) {
        if (CharSequenceUtil.isNotBlank(queryResult.getSerialNo())) {
            receipt.setSerialNo(queryResult.getSerialNo());
        }
        if (CharSequenceUtil.isNotBlank(queryResult.getDigitInvoiceNo())) {
            receipt.setDigitInvoiceNo(queryResult.getDigitInvoiceNo());
        }
        if (CharSequenceUtil.isNotBlank(queryResult.getInvoiceCode())) {
            receipt.setInvoiceCode(queryResult.getInvoiceCode());
        }
        if (CharSequenceUtil.isNotBlank(queryResult.getInvoiceNo())) {
            receipt.setInvoiceNo(queryResult.getInvoiceNo());
        }
        if (CharSequenceUtil.isNotBlank(queryResult.getOfdUrl())) {
            receipt.setOfdUrl(queryResult.getOfdUrl());
        }
        if (CharSequenceUtil.isNotBlank(queryResult.getXmlUrl())) {
            receipt.setXmlUrl(queryResult.getXmlUrl());
        }

        String bwStatus = queryResult.getStatus();
        if (BW_STATUS_SUCCESS.equals(bwStatus)) {
            if (CharSequenceUtil.isNotBlank(queryResult.getPdfUrl())) {
                receipt.setInvoiceAddress(queryResult.getPdfUrl());
            }
            receipt.setReceiptStatus(ReceiptStatusEnum.INVOICED.getCode());
            receipt.setFailReason("");
        } else if (BW_STATUS_FAILED.equals(bwStatus)) {
            receipt.setReceiptStatus(ReceiptStatusEnum.FAILED.getCode());
            receipt.setFailReason(CharSequenceUtil.blankToDefault(
                    queryResult.getErrorMessage(),
                    CharSequenceUtil.blankToDefault(queryResult.getStatusMessage(), "百望开票失败")));
        } else if (BW_STATUS_INVALID.equals(bwStatus)) {
            receipt.setFailReason("发票已作废");
        } else if (BW_STATUS_INVOICING.equals(bwStatus)) {
            receipt.setReceiptStatus(ReceiptStatusEnum.INVOICING.getCode());
        }
    }

    /**
     * 将本地发票类型映射为百望数电票种编码：增值税专用发票 -> 01，电子普通发票 -> 02。
     *
     * @param receiptType 本地发票类型
     * @return 百望数电票种编码
     */
    private String resolveInvoiceTypeCode(String receiptType) {
        String normalized = ReceiptInvoiceTypeEnum.toStoredLabel(receiptType);
        return ReceiptInvoiceTypeEnum.VAT_SPECIAL.getLabel().equals(normalized)
                ? INVOICE_TYPE_CODE_SPECIAL
                : INVOICE_TYPE_CODE_ORDINARY;
    }

    /**
     * 解析购方名称（优先单位名称 -> 发票抬头 -> 个人名称 -> 默认「个人」）。
     *
     * @param receipt 发票实体
     * @return 购方名称
     */
    private String resolveBuyerName(Receipt receipt) {
        if (CharSequenceUtil.isNotBlank(receipt.getCompanyName())) {
            return receipt.getCompanyName().trim();
        }
        if (CharSequenceUtil.isNotBlank(receipt.getReceiptTitle())) {
            return receipt.getReceiptTitle().trim();
        }
        if (CharSequenceUtil.isNotBlank(receipt.getPersonalName())) {
            return receipt.getPersonalName().trim();
        }
        return "个人";
    }

    /**
     * 规范化冲红原因编码（合法取值 1/2/3/4，默认 1-销货退回）。
     *
     * @param redInvoiceLabel 传入冲红原因编码
     * @return 合法的百望冲红原因编码
     */
    private String normalizeRedReason(String redInvoiceLabel) {
        if ("1".equals(redInvoiceLabel) || "2".equals(redInvoiceLabel)
                || "3".equals(redInvoiceLabel) || "4".equals(redInvoiceLabel)) {
            return redInvoiceLabel;
        }
        return "1";
    }

    /**
     * 按百望接口长度限制（90 字符）截断商品名称。
     *
     * @param name 原始商品名称
     * @return 截断后的合法商品名称
     */
    private String truncateGoodsName(String name) {
        String text = CharSequenceUtil.isBlank(name) ? "商品明细" : name.trim();
        return text.length() > 90 ? text.substring(0, 90) : text;
    }
}
