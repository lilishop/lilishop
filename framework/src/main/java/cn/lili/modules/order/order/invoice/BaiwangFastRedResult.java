package cn.lili.modules.order.order.invoice;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;

/**
 * 百望云快捷冲红响应模型，映射 baiwang.s.outputinvoice.fastRed 返回的核心字段。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
@Data
@Schema(description = "百望云快捷冲红响应")
public class BaiwangFastRedResult implements Serializable {

    private static final long serialVersionUID = 1L;

    @Schema(description = "红票申请流水号")
    private String serialNo;

    @Schema(description = "红票开票单号")
    private String orderNo;

    @Schema(description = "红字信息表申请号（税控票适用）")
    private String redInfoSerialNo;

    @Schema(description = "红字确认单申请号（数电票适用）")
    private String redConfirmSerialNo;
}
