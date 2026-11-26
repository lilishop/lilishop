package cn.lili.modules.procurement;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.procurement.entity.dos.DamageReport;
import cn.lili.modules.procurement.entity.dos.DamageReportItem;
import cn.lili.modules.procurement.entity.dos.ProcurementInbound;
import cn.lili.modules.procurement.entity.dos.ProcurementOrder;
import cn.lili.modules.procurement.entity.dos.ProcurementOrderItem;
import cn.lili.modules.procurement.entity.dto.DamageReportItemDTO;
import cn.lili.modules.procurement.entity.dto.ProcurementOrderCreateDTO;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * 采购与报损管理链路十进制精度测试
 * 覆盖报损单、报损明细、采购单、采购明细及入库单高精度金额与税额计算
 *
 * @author Bulbasaur
 * @since 2026-11-26
 */
class ProcurementAndDamageReportDecimalTest {

    @Test
    @DisplayName("测试报损明细金额计算与报损单总额累加无浮点误差")
    void testDamageReportItemAndTotalAmountDecimal() {
        DamageReport report = new DamageReport();
        List<DamageReportItem> items = new ArrayList<>();

        // 明细 1：单价 19.99，数量 3 -> 59.97
        DamageReportItem item1 = new DamageReportItem();
        item1.setUnitPrice(new BigDecimal("19.99"));
        item1.setQuantity(3);
        item1.setAmount(CurrencyUtil.mulDecimal(item1.getUnitPrice(), BigDecimal.valueOf(item1.getQuantity())).setScale(2, RoundingMode.HALF_UP));
        items.add(item1);

        // 明细 2：单价 0.01，数量 7 -> 0.07
        DamageReportItem item2 = new DamageReportItem();
        item2.setUnitPrice(new BigDecimal("0.01"));
        item2.setQuantity(7);
        item2.setAmount(CurrencyUtil.mulDecimal(item2.getUnitPrice(), BigDecimal.valueOf(item2.getQuantity())).setScale(2, RoundingMode.HALF_UP));
        items.add(item2);

        // 明细 3：单价 100.05，数量 2 -> 200.10
        DamageReportItem item3 = new DamageReportItem();
        item3.setUnitPrice(new BigDecimal("100.05"));
        item3.setQuantity(2);
        item3.setAmount(CurrencyUtil.mulDecimal(item3.getUnitPrice(), BigDecimal.valueOf(item3.getQuantity())).setScale(2, RoundingMode.HALF_UP));
        items.add(item3);

        int totalQty = 0;
        BigDecimal totalAmount = BigDecimal.ZERO;
        for (DamageReportItem it : items) {
            totalQty += it.getQuantity();
            totalAmount = CurrencyUtil.addMoney(totalAmount, it.getAmount());
        }
        report.setTotalQuantity(totalQty);
        report.setTotalAmount(totalAmount);

        assertEquals(new BigDecimal("59.97"), item1.getAmount());
        assertEquals(new BigDecimal("0.07"), item2.getAmount());
        assertEquals(new BigDecimal("200.10"), item3.getAmount());
        assertEquals(12, report.getTotalQuantity());
        // 59.97 + 0.07 + 200.10 = 260.14
        assertEquals(new BigDecimal("260.14"), report.getTotalAmount());
    }

    @Test
    @DisplayName("测试采购订单明细税率换算、含税小计与不含税小计高精度保留")
    void testProcurementOrderItemTaxAndSubtotalCalculation() {
        ProcurementOrderItem item = new ProcurementOrderItem();
        item.setRetailPrice(new BigDecimal("99.90"));
        item.setQuantity(10);
        item.setTaxRate(13);

        BigDecimal unitPriceWithTax = new BigDecimal("50.00");
        item.setUnitPriceWithTax(unitPriceWithTax);

        // 不含税单价 = unitPriceWithTax / (1 + 13/100) = 50.00 / 1.13 ≈ 44.24778... -> 44.25
        BigDecimal taxDivisor = BigDecimal.ONE.add(BigDecimal.valueOf(item.getTaxRate()).divide(BigDecimal.valueOf(100), 4, RoundingMode.HALF_UP));
        BigDecimal unitWithoutTax = CurrencyUtil.divDecimal(unitPriceWithTax, taxDivisor, 2, RoundingMode.HALF_UP);
        item.setUnitPriceWithoutTax(unitWithoutTax);

        BigDecimal qty = BigDecimal.valueOf(item.getQuantity());
        BigDecimal subtotalWithTax = CurrencyUtil.mulDecimal(unitPriceWithTax, qty).setScale(2, RoundingMode.HALF_UP);
        BigDecimal subtotalWithoutTax = CurrencyUtil.mulDecimal(unitWithoutTax, qty).setScale(2, RoundingMode.HALF_UP);
        item.setSubtotalWithTax(subtotalWithTax);
        item.setSubtotalWithoutTax(subtotalWithoutTax);

        assertEquals(new BigDecimal("44.25"), item.getUnitPriceWithoutTax());
        assertEquals(new BigDecimal("500.00"), item.getSubtotalWithTax());
        assertEquals(new BigDecimal("442.50"), item.getSubtotalWithoutTax());
        assertEquals(new BigDecimal("99.90"), item.getRetailPrice());
    }

    @Test
    @DisplayName("测试采购订单多明细汇总金额纯BigDecimal累加")
    void testProcurementOrderAggregationWithOddValues() {
        ProcurementOrder order = new ProcurementOrder();
        List<ProcurementOrderItem> items = new ArrayList<>();

        // 子项 1：12.33 * 3 = 36.99
        ProcurementOrderItem item1 = new ProcurementOrderItem();
        item1.setUnitPriceWithTax(new BigDecimal("12.33"));
        item1.setQuantity(3);
        item1.setSubtotalWithTax(CurrencyUtil.mulDecimal(item1.getUnitPriceWithTax(), BigDecimal.valueOf(item1.getQuantity())).setScale(2, RoundingMode.HALF_UP));
        items.add(item1);

        // 子项 2：7.77 * 2 = 15.54
        ProcurementOrderItem item2 = new ProcurementOrderItem();
        item2.setUnitPriceWithTax(new BigDecimal("7.77"));
        item2.setQuantity(2);
        item2.setSubtotalWithTax(CurrencyUtil.mulDecimal(item2.getUnitPriceWithTax(), BigDecimal.valueOf(item2.getQuantity())).setScale(2, RoundingMode.HALF_UP));
        items.add(item2);

        // 子项 3：0.01 * 10 = 0.10
        ProcurementOrderItem item3 = new ProcurementOrderItem();
        item3.setUnitPriceWithTax(new BigDecimal("0.01"));
        item3.setQuantity(10);
        item3.setSubtotalWithTax(CurrencyUtil.mulDecimal(item3.getUnitPriceWithTax(), BigDecimal.valueOf(item3.getQuantity())).setScale(2, RoundingMode.HALF_UP));
        items.add(item3);

        int totalQty = 0;
        BigDecimal totalAmount = BigDecimal.ZERO;
        for (ProcurementOrderItem item : items) {
            totalQty += item.getQuantity();
            totalAmount = CurrencyUtil.addMoney(totalAmount, item.getSubtotalWithTax());
        }
        order.setTotalQuantity(totalQty);
        order.setTotalAmount(totalAmount);

        assertEquals(15, order.getTotalQuantity());
        // 36.99 + 15.54 + 0.10 = 52.63
        assertEquals(new BigDecimal("52.63"), order.getTotalAmount());
    }

    @Test
    @DisplayName("测试采购入库单合计入库成本与合计零售金额计算")
    void testProcurementInboundTotalCostAndRetailCalculation() {
        ProcurementInbound inbound = new ProcurementInbound();

        // 模拟采购明细与入库数量
        // 子项 1：含税单价 15.50，零售价 25.00，入库 4 件
        BigDecimal cost1 = CurrencyUtil.mulDecimal(new BigDecimal("15.50"), BigDecimal.valueOf(4)).setScale(2, RoundingMode.HALF_UP);
        BigDecimal retail1 = CurrencyUtil.mulDecimal(new BigDecimal("25.00"), BigDecimal.valueOf(4)).setScale(2, RoundingMode.HALF_UP);

        // 子项 2：含税单价 3.33，零售价 5.99，入库 3 件
        BigDecimal cost2 = CurrencyUtil.mulDecimal(new BigDecimal("3.33"), BigDecimal.valueOf(3)).setScale(2, RoundingMode.HALF_UP);
        BigDecimal retail2 = CurrencyUtil.mulDecimal(new BigDecimal("5.99"), BigDecimal.valueOf(3)).setScale(2, RoundingMode.HALF_UP);

        BigDecimal totalCost = CurrencyUtil.addMoney(cost1, cost2);
        BigDecimal totalRetail = CurrencyUtil.addMoney(retail1, retail2);

        inbound.setTotalCost(totalCost);
        inbound.setTotalRetailAmount(totalRetail);

        assertEquals(new BigDecimal("62.00"), cost1);
        assertEquals(new BigDecimal("100.00"), retail1);
        assertEquals(new BigDecimal("9.99"), cost2);
        assertEquals(new BigDecimal("17.97"), retail2);
        // 62.00 + 9.99 = 71.99
        assertEquals(new BigDecimal("71.99"), inbound.getTotalCost());
        // 100.00 + 17.97 = 117.97
        assertEquals(new BigDecimal("117.97"), inbound.getTotalRetailAmount());
    }

    @Test
    @DisplayName("测试采购与报损请求DTO高精度数据传输对象映射")
    void testDamageReportItemDTOAndProcurementDTOPrecision() {
        DamageReportItemDTO damageDto = new DamageReportItemDTO();
        damageDto.setGoodsId("G1001");
        damageDto.setSkuId("SKU1001");
        damageDto.setGoodsName("测试报损商品");
        damageDto.setQuantity(5);
        damageDto.setUnitPrice(new BigDecimal("88.88"));

        assertEquals(new BigDecimal("88.88"), damageDto.getUnitPrice());

        ProcurementOrderCreateDTO.Item procurementItem = new ProcurementOrderCreateDTO.Item();
        procurementItem.setGoodsId("G2001");
        procurementItem.setSkuId("SKU2001");
        procurementItem.setGoodsName("测试采购商品");
        procurementItem.setQuantity(20);
        procurementItem.setRetailPrice(new BigDecimal("199.99"));
        procurementItem.setUnitPriceWithTax(new BigDecimal("120.50"));
        procurementItem.setTaxRate(9);

        assertEquals(new BigDecimal("199.99"), procurementItem.getRetailPrice());
        assertEquals(new BigDecimal("120.50"), procurementItem.getUnitPriceWithTax());
        assertEquals(Integer.valueOf(9), procurementItem.getTaxRate());
    }
}
