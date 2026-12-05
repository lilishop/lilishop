package cn.lili.modules.order.order.entity.dos;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import lombok.Data;
import lombok.EqualsAndHashCode;    
import io.swagger.v3.oas.annotations.media.Schema;

import java.math.BigDecimal;


/**
 * 发票
 *
 * @author Bulbasaur
 * @since 2020/11/28 11:38
 */
@Data
@TableName("li_receipt")
@Schema(description = "发票")
@EqualsAndHashCode(callSuper = false)
public class Receipt extends BaseEntity {

    private static final long serialVersionUID = -8210927482915675995L;

    @Schema(description = "订单编号")
    private String orderSn;

    @Schema(description = "发票抬头")
    private String receiptTitle;

    @Schema(description = "个人名称")
    private String personalName;

    @Schema(description = "单位名称")
    private String companyName;

    @Schema(description = "发票地址(URL)")
    private String invoiceAddress;

    @Schema(description = "发票类型", allowableValues = {"电子普通发票", "增值税专用发票"}, example = "电子普通发票")
    private String receiptType;

    @Schema(description = "纳税人识别号")
    private String taxpayerId;

    @Schema(description = "收票人手机号")
    private String receiptPhone;

    @Schema(description = "收票人邮箱")
    private String receiptEmail;

    @Schema(description = "单位地址")
    private String companyAddress;

    @Schema(description = "单位电话")
    private String companyPhone;

    @Schema(description = "开户银行")
    private String bankName;

    @Schema(description = "银行账户")
    private String bankAccount;

    @Schema(description = "发票内容")
    private String receiptContent;

    @Schema(description = "发票金额（元）")
    private BigDecimal receiptPrice;

    @Schema(description = "客户ID")
    private String memberId;

    @Schema(description = "客户名称")
    private String memberName;

    @Schema(description = "商家ID")
    private String storeId;

    @Schema(description = "商家名称")
    private String storeName;

    @Schema(description = "发票状态：0-未开票，1-已开票，2-开票中，3-开票失败，4-已冲红")
    private Integer receiptStatus;

    @Schema(description = "发票详情")
    private String receiptDetail;

    @Schema(description = "百望蓝票申请流水号")
    private String serialNo;

    @Schema(description = "提交百望的蓝票开票单号（全局唯一，防重复提交）")
    private String invoiceOrderNo;

    @Schema(description = "数电发票号码（开票完成后回填，数电票冲红必填）")
    private String digitInvoiceNo;

    @Schema(description = "传统税控发票代码（非数电票时回填）")
    private String invoiceCode;

    @Schema(description = "传统税控发票号码（非数电票时回填）")
    private String invoiceNo;

    @Schema(description = "电子发票 OFD 版式文件地址")
    private String ofdUrl;

    @Schema(description = "电子发票 XML 文件地址")
    private String xmlUrl;

    @Schema(description = "电子发票开具或冲红失败原因")
    private String failReason;

    @Schema(description = "百望红字发票申请流水号")
    private String redSerialNo;

    @Schema(description = "提交百望的红票开票单号")
    private String redOrderNo;

    @Schema(description = "红字发票 PDF 下载地址")
    private String redPdfUrl;

}
