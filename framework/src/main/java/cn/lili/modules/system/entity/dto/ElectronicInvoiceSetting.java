package cn.lili.modules.system.entity.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;

/**
 * 电子发票系统设置（百望云小微开放平台参数及销方默认开票配置）
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
@Data
@Schema(description = "电子发票系统设置")
public class ElectronicInvoiceSetting implements Serializable {

    private static final long serialVersionUID = 1L;

    @Schema(description = "是否开启百望电子发票，true-开启，false-关闭（关闭时保留手动上传发票附件模式）")
    private Boolean enabled = Boolean.FALSE;

    @Schema(description = "电子开票主体模式：STORE-商家电子开票（商家端可操作电子开票），PLATFORM-平台电子开票（仅平台管理端操作电子开票）")
    private String issuerMode = "STORE";

    @Schema(description = "百望开放平台请求网关地址，沙箱：https://sandbox-openapi.baiwang.com/router/rest，正式：https://openapi.baiwang.com/router/rest")
    private String gatewayUrl = "https://sandbox-openapi.baiwang.com/router/rest";

    @Schema(description = "百望开放平台开发者 appKey")
    private String appKey = "";

    @Schema(description = "百望开放平台开发者 appSecret")
    private String appSecret = "";

    @Schema(description = "百望租户管理员账号（具备开放平台授权权限）")
    private String username = "";

    @Schema(description = "百望租户管理员密码（明文配置，服务端按 MD5+SHA1 规则加密换取 token）")
    private String password = "";

    @Schema(description = "百望开放平台用户盐值")
    private String userSalt = "";

    @Schema(description = "销方纳税人识别号")
    private String taxNo = "";

    @Schema(description = "开票终端编码或数电账号（可选，按百望开票设备/数电配置填写）")
    private String invoiceTerminalCode = "";

    @Schema(description = "默认开票员姓名")
    private String drawer = "";

    @Schema(description = "默认增值税税率（小数形式，如 0.13 表示 13%，0.01 表示 1%）")
    private String defaultTaxRate = "0.13";

    @Schema(description = "默认19位税收分类编码（留空时由百望按商品名称自动匹配）")
    private String defaultGoodsCode = "";
}
