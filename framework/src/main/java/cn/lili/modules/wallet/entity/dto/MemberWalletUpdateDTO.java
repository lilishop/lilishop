package cn.lili.modules.wallet.entity.dto;

import java.math.BigDecimal;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Data;

/**
 * 客户余额变动模型
 *
 * @author Chopper
 * @version v1.0
 * 2021-12-01 09:35
 */
@Data
@AllArgsConstructor
public class MemberWalletUpdateDTO {

    @Schema(description = "变动金额，单位元，必须为正数且可精确表示到分，由钱包服务统一校验")
    private BigDecimal money;
    @Schema(description = "变动客户id")
    private String memberId;
    @Schema(description = "日志详情")
    private String detail;

    @Schema(description = "变动业务原因")
    private String serviceType;
}
