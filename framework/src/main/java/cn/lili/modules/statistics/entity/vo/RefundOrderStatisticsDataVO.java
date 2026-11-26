package cn.lili.modules.statistics.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 退款统计VO
 *
 * @author Bulbasaur
 * @since 2020/12/10 11:24
 */
@Data
public class RefundOrderStatisticsDataVO {

    @Schema(description = "售后SN")
    private String refundSn;

    @Schema(description = "商家名称 ")
    private String storeName;

    @Schema(description = "客户名称")
    private String memberName;

    @Schema(description = "商品名称")
    private String name;

    @Schema(description = "规格内容")
    private String specs;

    @Schema(description = "实际退款金额（元）")
    private BigDecimal finalPrice;
}
