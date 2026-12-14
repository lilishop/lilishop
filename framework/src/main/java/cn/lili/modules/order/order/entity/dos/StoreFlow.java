package cn.lili.modules.order.order.entity.dos;

import java.math.BigDecimal;
import java.math.RoundingMode;
import cn.hutool.core.date.DateUtil;
import com.alibaba.fastjson2.JSON;
import cn.lili.common.utils.BeanUtil;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.entity.enums.FlowTypeEnum;
import cn.lili.modules.order.order.entity.enums.ProfitSharingStatusEnum;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.mybatis.BaseIdEntity;
import com.baomidou.mybatisplus.annotation.FieldFill;
import com.baomidou.mybatisplus.annotation.TableField;
import com.baomidou.mybatisplus.annotation.TableName;
import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.modules.order.order.entity.enums.ActivitySettlementTypeEnum;
import cn.lili.modules.store.entity.enums.StoreCommissionModeEnum;
import lombok.Data;
import lombok.EqualsAndHashCode;
import lombok.NoArgsConstructor;
import org.springframework.data.annotation.CreatedDate;
import org.springframework.format.annotation.DateTimeFormat;

import java.util.Date;

/**
 * 商家订单流水
 *
 * @author Chopper
 * @since 2020/11/17 7:31 下午
 */
@Data
@TableName("li_store_flow")
@Schema(description = "商家订单流水")
@NoArgsConstructor
@EqualsAndHashCode(callSuper = true)
public class StoreFlow extends BaseIdEntity {

    private static final long serialVersionUID = -5998757398902747939L;

    @Schema(description = "流水编号")
    private String sn;

    @Schema(description = "订单sn")
    private String orderSn;

    @Schema(description = "子订单sn")
    private String orderItemSn;

    @Schema(description = "售后SN")
    private String refundSn;

    @Schema(description = "店铺id")
    private String storeId;

    @Schema(description = "店铺名称 ")
    private String storeName;

    @Schema(description = "客户id")
    private String memberId;

    @Schema(description = "客户名称")
    private String memberName;


    @Schema(description = "商品ID")
    private String goodsId;

    @Schema(description = "商品名称")
    private String goodsName;

    @Schema(description = "货品ID")
    private String skuId;

    @Schema(description = "图片")
    private String image;

    @Schema(description = "分类ID")
    private String categoryId;

    @Schema(description = "规格json")
    private String specs;


    /**
     * @see FlowTypeEnum
     */
    @Schema(description = "流水类型：PAY/REFUND 支付/退款", allowableValues = "PAY,REFUND")
    private String flowType;

    /**
     * @see cn.lili.modules.order.order.entity.enums.OrderPromotionTypeEnum
     */
    @Schema(description = "订单促销类型")
    private String orderPromotionType;

    @Schema(description = "活动结算类型：NONE无活动结算、POINTS积分商品、KANJIA砍价商品、LOTTERY抽奖商品；来源在付款或奖品收货时冻结，退款沿用原付款类型")
    private String activitySettlementType = "NONE";

    @Schema(description = "活动商品结算金额，单位元，最多两位小数；积分和砍价取约定结算价，抽奖取中奖售价，退款为本次冲回金额；已包含于商家应结，不重复相加")
    private BigDecimal activitySettlementPrice = BigDecimal.ZERO;

    @Schema(description = "平台优惠券 使用金额，单位元")
    private BigDecimal siteCouponPrice;

    @Schema(description = "站点优惠券补贴比例")
    private Double siteCouponPoint;

    @Schema(description = "站点优惠券补贴金额，单位元")
    private BigDecimal siteCouponCommission;

    @Schema(description = "礼品卡平台补贴金额（抵扣金额，由平台承担），单位元")
    private BigDecimal giftCardSubsidyPrice;
    @Schema(description = "平台承担的付费会员优惠金额，退款流水记录冲回金额，单位元")
    private BigDecimal paidMemberSubsidyPrice;
    public BigDecimal getPaidMemberSubsidyPrice() { return paidMemberSubsidyPrice == null ? BigDecimal.ZERO : paidMemberSubsidyPrice; }

    @Schema(description = "单品分销返现支出，单位元")
    private BigDecimal distributionRebate;

    @Schema(description = "下单时平台佣金来源快照：CATEGORY按商品分类，STORE按店铺统一比例；空表示历史流水或免计佣活动")
    private String commissionMode;

    @Schema(description = "下单时平台佣金比例快照，单位百分数（如10.00表示10%）")
    private BigDecimal commissionRate;

    @Schema(description = "平台收取交易佣金，单位元")
    private BigDecimal commissionPrice;

    @Schema(description = "流水金额（用户实际支付现金，已扣礼品卡），单位元")
    private BigDecimal finalPrice;

    @Schema(description = "商家结算计费基数，含平台补贴；抽奖为中奖售卖价快照，用户实付为0，单位元")
    private BigDecimal settlementBasePrice;

    @Schema(description = "最终结算金额（商家入账），单位元")
    private BigDecimal billPrice;

    @Schema(description = "第三方交易流水号")
    private String transactionId;

    /**
     * @see PaymentMethodEnum
     */
    @Schema(description = "支付方式名称；LOTTERY表示平台承担的商品抽奖，不是用户现金支付")
    private String paymentName;

    @Schema(description = "销售量")
    private Integer num;

    @CreatedDate
    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @DateTimeFormat(pattern = "yyyy-MM-dd HH:mm:ss")
    @TableField(fill = FieldFill.INSERT)
    @Schema(description = "创建时间", hidden = true)
    private Date createTime;

    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @DateTimeFormat(pattern = "yyyy-MM-dd HH:mm:ss")
    @TableField(fill = FieldFill.INSERT)
    @Schema(description = "结算时间", hidden = true)
    private Date billTime;

    @Schema(description = "是否全部退款，true为全部退款")
    private Boolean fullRefund;

    /**
     * @see ProfitSharingStatusEnum
     */
    @Schema(description = "分账状态")
    private String profitSharingStatus;

    @Schema(description = "实际分账金额DTO", hidden = true)
    private String profitSharing;


    public StoreFlow(Order order, OrderItem item, FlowTypeEnum flowTypeEnum) {
        //获取订单促销类型,如果为促销订单则获取促销商品并获取结算价
        String promotionType = order.getOrderPromotionType();
        BeanUtil.copyProperties(item, this);

        //去掉orderitem的时间。
        this.setCreateTime(null);
        //入账
        this.setId(SnowFlake.getIdStr());
        this.setFlowType(flowTypeEnum.name());
        this.setSn(SnowFlake.createStr("SF"));
        this.setOrderSn(item.getOrderSn());
        this.setOrderItemSn(item.getSn());
        this.setStoreId(order.getStoreId());
        this.setStoreName(order.getStoreName());
        this.setMemberId(order.getMemberId());
        this.setMemberName(order.getMemberName());
        this.setGoodsName(item.getGoodsName());
        this.setOrderPromotionType(item.getPromotionType());
        //格式化订单价格详情
        PriceDetailDTO priceDetailDTO = JSON.parseObject(item.getPriceDetail(), PriceDetailDTO.class);
        //站点优惠券比例=最大比例(100)-店铺承担比例
        this.setSiteCouponPoint(CurrencyUtil.sub(100, priceDetailDTO.getSiteCouponPoint()));
        //平台优惠券 使用金额
        this.setSiteCouponPrice(priceDetailDTO.getSiteCouponPrice());
        //站点优惠券佣金（站点优惠券承担金额=优惠券金额 * (站点承担比例/100)）
        if (this.getSiteCouponPrice() != null && this.getSiteCouponPoint() != null) {
            BigDecimal pointRatio = BigDecimal.valueOf(this.getSiteCouponPoint()).divide(BigDecimal.valueOf(100), 4, RoundingMode.HALF_UP);
            this.setSiteCouponCommission(CurrencyUtil.scaleMoney(CurrencyUtil.mulDecimal(this.getSiteCouponPrice(), pointRatio), RoundingMode.HALF_UP));
        } else {
            this.setSiteCouponCommission(BigDecimal.ZERO);
        }

        BigDecimal giftCardSubsidy = priceDetailDTO.getGiftCardPrice() != null ? priceDetailDTO.getGiftCardPrice() : BigDecimal.ZERO;
        this.setGiftCardSubsidyPrice(giftCardSubsidy);
        this.setPaidMemberSubsidyPrice(priceDetailDTO.getPaidMemberSubsidy() != null ? priceDetailDTO.getPaidMemberSubsidy() : BigDecimal.ZERO);
        this.setFinalPrice(item.getPriceDetailDTO().getFlowPrice());
        this.setSettlementBasePrice(CurrencyUtil.addMoney(this.getFinalPrice(), giftCardSubsidy, this.getPaidMemberSubsidyPrice()));
        this.setCommissionMode(CharSequenceUtil.isNotBlank(priceDetailDTO.getPlatFormCommissionMode())
                ? priceDetailDTO.getPlatFormCommissionMode()
                : StoreCommissionModeEnum.CATEGORY.name());
        Double commissionPoint = priceDetailDTO.getPlatFormCommissionPoint();
        this.setCommissionRate(commissionPoint != null
                ? BigDecimal.valueOf(commissionPoint).setScale(2, RoundingMode.HALF_UP)
                : BigDecimal.ZERO.setScale(2, RoundingMode.HALF_UP));
        this.setCommissionPrice(item.getPriceDetailDTO().getPlatFormCommission());
        this.setDistributionRebate(item.getPriceDetailDTO().getDistributionCommission());
        this.setBillPrice(item.getPriceDetailDTO().getBillPrice());
        // 使用订单主类型确定唯一结算来源，商品项促销标签可能叠加，不用于判定结算类型。
        ActivitySettlementTypeEnum settlementType = ActivitySettlementTypeEnum.fromOrderPromotion(promotionType);
        this.setActivitySettlementType(settlementType.name());
        if (settlementType != ActivitySettlementTypeEnum.NONE) {
            this.setActivitySettlementPrice(priceDetailDTO.getSettlementPrice() != null ? priceDetailDTO.getSettlementPrice() : BigDecimal.ZERO);
        }
        //添加支付方式
        this.setPaymentName(order.getPaymentMethod());
        //添加第三方支付流水号
        this.setTransactionId(order.getReceivableNo());
        //默认结算时间180天
        if (flowTypeEnum.equals(FlowTypeEnum.PAY)) {
            this.billTime = DateUtil.offsetDay(new Date(), 180);
            this.fullRefund = false;
        }
    }

}
