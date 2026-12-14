package cn.lili.modules.store.entity.vos;

import java.math.BigDecimal;
import com.baomidou.mybatisplus.annotation.FieldFill;
import com.baomidou.mybatisplus.annotation.TableField;
import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import org.springframework.data.annotation.CreatedDate;
import org.springframework.format.annotation.DateTimeFormat;

import java.util.Date;

/**
 * 店铺流水下载
 * @author Bulbasaur
 * @date: 2021/8/13 4:14 下午
 *
 */
@Data
public class StoreFlowPayDownloadVO {

    @CreatedDate
    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @DateTimeFormat(pattern = "yyyy-MM-dd HH:mm:ss")
    @TableField(fill = FieldFill.INSERT)
    @Schema(description = "创建时间", hidden = true)
    private Date createTime;

    @Schema(description = "订单sn")
    private String orderSn;

    @Schema(description = "业务类型，LOTTERY为抽奖商品结算，其余为订单促销类型")
    private String orderPromotionType;

    @Schema(description = "店铺名称 ")
    private String storeName;

    @Schema(description = "商品名称")
    private String goodsName;

    @Schema(description = "销售量")
    private Integer num;

    @Schema(description = "流水金额（用户实付现金），单位元")
    private BigDecimal finalPrice;

    @Schema(description = "礼品卡平台补贴金额，单位元")
    private BigDecimal giftCardSubsidyPrice;

    @Schema(description = "商家结算计费基数，单位元")
    private BigDecimal settlementBasePrice;

    @Schema(description = "下单时平台佣金来源快照：CATEGORY按商品分类，STORE按店铺统一比例")
    private String commissionMode;

    @Schema(description = "下单时平台佣金比例快照，单位百分数（如10.00表示10%）")
    private BigDecimal commissionRate;

    @Schema(description = "平台收取交易佣金，单位元")
    private BigDecimal commissionPrice;

    @Schema(description = "平台优惠券 使用金额，单位元")
    private BigDecimal siteCouponPrice;

    @Schema(description = "单品分销返现支出，单位元")
    private BigDecimal distributionRebate;

    @Schema(description = "活动结算类型：NONE无活动结算、POINTS积分商品、KANJIA砍价商品、LOTTERY抽奖商品；来源在付款或奖品收货时冻结，退款沿用原付款类型")
    private String activitySettlementType = "NONE";

    @Schema(description = "活动商品结算金额，单位元，最多两位小数；积分和砍价取约定结算价，抽奖取中奖售价，退款为本次冲回金额；已包含于商家应结，不重复相加")
    private BigDecimal activitySettlementPrice = BigDecimal.ZERO;

    @Schema(description = "最终结算金额，单位元")
    private BigDecimal billPrice;

    @Schema(description = "支付方式")
    private String paymentName;

    @Schema(description = "第三方交易流水号")
    private String transactionId;
}
