package cn.lili.modules.promotion.entity.dos;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import com.baomidou.mybatisplus.annotation.TableField;
import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;
import java.util.Date;
import java.math.BigDecimal;

/**
 * 商品抽奖领奖及包邮履约凭据，主键与抽奖记录一致，提交地址后生成零现金奖品订单，确认收货后进入商家正常账期结算。
 * 待填地址仅在中奖后14天内有效，提交后依次为待发货、已发货、已收货。
 * 仅未填地址记录可转为过期并归还商品；不恢复抽奖次数、积分或奖池累计名额。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
@Data
@EqualsAndHashCode(callSuper = true)
@TableName("li_lottery_claim")
public class LotteryClaim extends BaseEntity {
    @Schema(description = "中奖会员ID，对应li_member.id")
    private String memberId;
    @Schema(description = "活动名称快照")
    private String activityName;
    @Schema(description = "奖项名称快照")
    private String prizeName;
    @Schema(description = "商品ID，对应li_goods.id")
    private String goodsId;
    @Schema(description = "中奖时预留的规格ID，对应li_goods_sku.id，每次一件")
    private String skuId;
    @Schema(description = "中奖时商品所属店铺ID，对应li_store.id")
    private String storeId;
    @Schema(description = "中奖时店铺名称快照，不随商家改名变化")
    private String storeName;
    @Schema(description = "中奖会员名称快照，用于商家结算流水，不使用收件人姓名代替")
    private String memberName;
    @Schema(description = "中奖时SKU售卖价快照，单位元，最多两位小数；确认收货后由平台全额结算给商家，不随调价变化")
    private BigDecimal settlementPrice;
    @Schema(description = "确认收货时生成的商家结算流水ID，对应li_store_flow.id；未入账为空")
    private String settlementFlowId;
    @TableField(exist = false)
    @Schema(description = "关联奖品订单编号，不落库；由领奖ID对应li_order.id查询，订单promotion_id关联本领奖ID，未生成时为空")
    private String orderSn;
    @Schema(description = "配置时商品名称快照")
    private String goodsName;
    @Schema(description = "配置时商品规格快照")
    private String goodsSpecs;
    @Schema(description = "配置时商品缩略图快照")
    private String goodsImage;
    @Schema(description = "状态：PENDING_ADDRESS待填地址、PENDING_SHIPMENT待发货、SHIPPED已发货、COMPLETED已收货、EXPIRED已过期")
    private String status;
    @Schema(description = "地址提交截止时间，Asia/Shanghai，中奖时起14乘24小时，不含此时刻；不限制发货时间")
    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    private Date deadline;
    @Schema(description = "待领奖站内信是否已成功写入，未成功时每分钟重试")
    private Boolean noticeSent = false;
    @Schema(description = "收件人姓名快照，提交后冻结，不随地址簿修改")
    private String receiverName;
    @Schema(description = "收件人手机号快照")
    private String receiverMobile;
    @Schema(description = "收件地区名称路径快照，逗号分隔")
    private String addressPath;
    @Schema(description = "收件地区ID路径快照，逗号分隔")
    private String addressIdPath;
    @Schema(description = "收件详细地址快照")
    private String addressDetail;
    @Schema(description = "提交的收货地址ID快照，对应li_member_address.id，用于幂等核对")
    private String addressId;
    @Schema(description = "地址提交时间，Asia/Shanghai")
    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    private Date claimedAt;
    @Schema(description = "物流公司ID，对应li_logistics.id")
    private String logisticsId;
    @Schema(description = "发货时物流公司名称快照")
    private String logisticsName;
    @Schema(description = "发货时物流公司编码快照")
    private String logisticsCode;
    @Schema(description = "物流运单号，发货后不可覆盖")
    private String logisticsNo;
    @Schema(description = "发货时间，Asia/Shanghai")
    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    private Date shippedAt;
    @Schema(description = "确认收货时间，Asia/Shanghai")
    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    private Date receivedAt;
}
