package cn.lili.modules.order.order.entity.dos;

import cn.lili.common.security.sensitive.Sensitive;
import cn.lili.common.security.sensitive.enums.SensitiveStrategy;
import cn.lili.modules.order.aftersale.entity.enums.ComplaintStatusEnum;
import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

import java.math.BigDecimal;
import java.util.Date;

/**
 * 售后交易投诉及发起时处理快照，兼容无售后关联的历史订单投诉。
 *
 * @author paulG
 * @since 2020/12/4
 **/
@EqualsAndHashCode(callSuper = true)
@Data
@TableName("li_order_complaint")
@Schema(description = "订单交易投诉")
public class OrderComplaint extends BaseEntity {

    private static final long serialVersionUID = 7185050229757228184L;


    @Schema(description = "投诉主题")
    private String complainTopic;

    @Schema(description = "投诉内容")
    private String content;

    @Schema(description = "投诉凭证图片")
    private String images;

    /**
     * @see ComplaintStatusEnum
     */
    @Schema(description = "交易投诉状态")
    private String complainStatus;

    @Schema(description = "申诉商家内容")
    private String appealContent;

    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @Schema(description = "申诉商家时间")
    private Date appealTime;

    @Schema(description = "申诉商家上传的图片")
    private String appealImages;

    @Schema(description = "订单号")
    private String orderSn;

    @Schema(description = "关联li_after_sale.sn；历史订单投诉为空，不追溯匹配售后")
    private String afterSaleSn;

    @Schema(description = "关联li_order_item.sn，由售后单确定；历史订单投诉为空")
    private String orderItemSn;

    @Schema(description = "发起时售后状态快照：REFUSE商家拒绝、SELLER_TERMINATION商家终止；历史投诉为空")
    private String afterSaleStatus;

    @Schema(description = "发起时商家审核或终止意见快照；后续售后操作不覆盖")
    private String afterSaleRemark;

    @Schema(description = "发起时售后申请退款金额快照，单位元；仅供争议处理，不作为退款指令")
    private BigDecimal applyRefundPrice;

    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @Schema(description = "下单时间")
    private Date orderTime;

    @Schema(description = "商品名称")
    private String goodsName;

    @Schema(description = "商品id")
    private String goodsId;

    @Schema(description = "sku主键")
    private String skuId;

    @Schema(description = "商品价格（元）")
    private BigDecimal goodsPrice;

    @Schema(description = "商品图片")
    private String goodsImage;

    @Schema(description = "新售后投诉为本次售后申请数量；历史订单投诉保持原购买数量口径")
    private Integer num;

    @Schema(description = "运费（元）")
    private BigDecimal freightPrice;

    @Schema(description = "订单金额（元）")
    private BigDecimal orderPrice;

    @Schema(description = "物流单号")
    private String logisticsNo;

    @Schema(description = "商家id")
    private String storeId;

    @Schema(description = "商家名称")
    private String storeName;

    @Schema(description = "客户id")
    private String memberId;

    @Schema(description = "客户名称")
    @Sensitive(strategy = SensitiveStrategy.PHONE)
    private String memberName;

    @Schema(description = "收货人")
    private String consigneeName;

    @Schema(description = "收货地址")
    private String consigneeAddressPath;

    @Schema(description = "收货人手机")
    private String consigneeMobile;

    @Schema(description = "仲裁结果")
    private String arbitrationResult;


}
