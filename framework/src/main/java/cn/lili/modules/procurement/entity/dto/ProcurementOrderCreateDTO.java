package cn.lili.modules.procurement.entity.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;
import java.util.List;

/**
 * 采购单创建请求对象
 * 承载采购单创建时的备注与商品明细
 * @author Bulbasaur
 * @since 2025-12-18
 */
@Data
public class ProcurementOrderCreateDTO {

    @Schema(description = "备注")
    private String remark;

    @Schema(description = "出入库原因ID")
    private String stockReasonId;

    @Schema(description = "商品明细")
    private List<Item> items;

    /**
     * 采购单创建商品明细项
     * @author Bulbasaur
     * @since 2025-12-18
     */
    @Data
    public static class Item {
        @Schema(description = "商品ID")
        private String goodsId;

        @Schema(description = "SKU ID")
        private String skuId;

        @Schema(description = "商品名称")
        private String goodsName;

        @Schema(description = "零售价（元）")
        private BigDecimal retailPrice;

        @Schema(description = "采购数量")
        private Integer quantity;

        @Schema(description = "税率(百分比整数)")
        private Integer taxRate;

        @Schema(description = "含税单价（元）")
        private BigDecimal unitPriceWithTax;
    }
}
