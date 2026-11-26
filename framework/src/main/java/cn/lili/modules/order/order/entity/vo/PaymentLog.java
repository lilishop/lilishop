package cn.lili.modules.order.order.entity.vo;

import java.math.BigDecimal;

import cn.lili.common.enums.ClientTypeEnum;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.mybatis.BaseEntity;
import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

import java.util.Date;

/**
 * 订单支付日志：实际为订单部分字段提取过来的一个vo
 *
 * @author Chopper
 * @since 2020/11/17 7:30 下午
 */
@Data
@EqualsAndHashCode(callSuper = false)
@Schema(description = "订单")
public class PaymentLog extends BaseEntity {


    private static final long serialVersionUID = 2233811628066468683L;
    @Schema(description = "订单编号")
    private String sn;

    @Schema(description = "交易编号 关联Trade")
    private String tradeSn;

    @Schema(description = "店铺ID")
    private String storeId;

    @Schema(description = "店铺名称")
    private String storeName;

    @Schema(description = "客户ID")
    private String memberId;

    @Schema(description = "用户名")
    private String memberName;

    /**
     * @see PayStatusEnum
     */
    @Schema(description = "付款状态")
    private String payStatus;

    @Schema(description = "第三方付款流水号")
    private String receivableNo;

    @Schema(description = "支付方式")
    private String paymentMethod;

    @Schema(description = "支付时间")
    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    private Date paymentTime;


    @Schema(description = "订单现金实付金额，单位元，直接查询li_order.flow_price，不重新计算优惠")
    private BigDecimal flowPrice;

    @Schema(description = "支付方式返回的交易号")
    private String payOrderNo;

    /**
     * @see ClientTypeEnum
     */
    @Schema(description = "订单来源")
    private String clientType;

    /**
     * @see OrderTypeEnum
     */
    @Schema(description = "订单类型")
    private String orderType;

}
