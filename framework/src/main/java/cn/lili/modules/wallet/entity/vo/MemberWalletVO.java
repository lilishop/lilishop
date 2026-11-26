package cn.lili.modules.wallet.entity.vo;

import java.math.BigDecimal;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;


/**
 * 客户预存款VO
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
@Data
@Schema(description = "客户预存款")
@NoArgsConstructor
@AllArgsConstructor
public class MemberWalletVO {

    @Schema(description = "客户预存款，单位元")
    private BigDecimal memberWallet;

    @Schema(description = "客户预存款冻结金额,提现使用，单位元")
    private BigDecimal memberFrozenWallet;


}
