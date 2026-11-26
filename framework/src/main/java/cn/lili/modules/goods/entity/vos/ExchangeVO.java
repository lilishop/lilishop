package cn.lili.modules.goods.entity.vos;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 兑换VO
 *
 * @author pikachu
 * @since 2020-02-26 23:24:13
 */
@Data
public class ExchangeVO {

    @Schema(description = "是否允许积分兑换")
    private Integer enableExchange;

    @Schema(description = "兑换所需金额（元）")
    private BigDecimal exchangeMoney;

    @Schema(description = "积分兑换所属分类")
    private Integer categoryId;

    @Schema(description = "积分兑换使用的积分")
    private Integer exchangePoint;
}
