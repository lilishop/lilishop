package cn.lili.modules.order.order.invoice;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;

/**
 * 百望云开票结果查询响应模型，映射 baiwang.s.outputinvoice.query 返回的核心字段。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
@Data
@Schema(description = "百望云开票结果查询响应")
public class BaiwangInvoiceQueryResult implements Serializable {

    private static final long serialVersionUID = 1L;

    @Schema(description = "申请流水号")
    private String serialNo;

    @Schema(description = "开票单号")
    private String orderNo;

    @Schema(description = "开票状态：00-开票中，01-开票完成，02-开票失败，03-发票已作废，04-发票作废中")
    private String status;

    @Schema(description = "开票状态描述")
    private String statusMessage;

    @Schema(description = "开票失败时的详细错误信息")
    private String errorMessage;

    @Schema(description = "数电发票号码（20位）")
    private String digitInvoiceNo;

    @Schema(description = "传统税控发票代码")
    private String invoiceCode;

    @Schema(description = "传统税控发票号码")
    private String invoiceNo;

    @Schema(description = "PDF 版式文件下载地址")
    private String pdfUrl;

    @Schema(description = "OFD 版式文件下载地址")
    private String ofdUrl;

    @Schema(description = "XML 发票文件下载地址")
    private String xmlUrl;

    @Schema(description = "开票时间，格式 yyyy-MM-dd HH:mm:ss")
    private String invoiceTime;
}
