package cn.lili.modules.system.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 用户提现设置VO
 *
 * @author Bulbasaur
 * @since 2023/3/1
 */
@Data
public class WithdrawalSettingVO {

    @Schema(description = "最低提现金额（元）")
    private BigDecimal minPrice;

    @Schema(description = "提现手续费（元）")
    private BigDecimal fee;

    @Schema(description = "提现类型 WECHAT、ALI")
    private String type;

    @Schema(description = "提现规则说明")
    private String withdrawRule;

}
