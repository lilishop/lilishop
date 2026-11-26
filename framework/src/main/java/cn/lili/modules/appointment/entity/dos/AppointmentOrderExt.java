package cn.lili.modules.appointment.entity.dos;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;
import lombok.NoArgsConstructor;

import java.math.BigDecimal;
import java.util.Date;

/**
 * 预约订单扩展，对应 {@code li_appointment_order_ext}
 *
 * @author Bulbasaur
 * @since 2026-09-20
 */
@Data
@EqualsAndHashCode(callSuper = true)
@NoArgsConstructor
@TableName("li_appointment_order_ext")
@Schema(description = "预约订单扩展")
public class AppointmentOrderExt extends BaseEntity {

    @Schema(description = "关联主订单编号，对应订单的 sn")
    private String orderSn;

    @Schema(description = "预约商品 SPU ID，对应商品 ID")
    private String goodsId;

    @Schema(description = "预约商品 SKU ID，对应商品规格 ID")
    private String skuId;

    @Schema(description = "提供预约服务的店铺 ID")
    private String storeId;

    @Schema(description = "下单会员 ID")
    private String memberId;

    @Schema(description = "下单时选择的服务方式：IN_STORE 到店，ON_SITE 上门")
    private String serviceMode;

    @Schema(description = "关联预约时段库存 ID，对应 li_appointment_slot_stock.id")
    private String slotStockId;

    @Schema(description = "下单时的预约日期快照，日期粒度为天，与时段时间组合确定预约时间")
    private Date slotDate;

    @Schema(description = "下单时的预约时段开始时间快照，格式 HH:mm")
    private String slotStartTime;

    @Schema(description = "下单时的预约时段结束时间快照，格式 HH:mm")
    private String slotEndTime;

    @Schema(description = "预约购买数量，单位件，用于时段库存扣减及核销码生成")
    private Integer quantity;

    @Schema(description = "预约服务联系人姓名")
    private String contactName;

    @Schema(description = "预约服务联系人电话")
    private String contactPhone;

    @Schema(description = "下单时提交的上门服务地址快照，保留本次预约的服务地址")
    private String serviceAddressSnapshot;

    @Schema(description = "下单时的补充表单答案 JSON，包含表单 ID、提交粒度、字段快照及按字段 ID 保存的答案")
    private String formAnswerJson;

    @Schema(description = "下单时的取消规则快照 JSON，包含 cancelMode 和 cancelHours（单位小时），供本订单退订判定")
    private String cancelPolicySnapshot;

    @Schema(description = "下单时店铺对应服务方式的工单可见性快照：true 可见，false 不可见；未配置时默认可见")
    private Boolean workOrderVisibleSnapshot;

    @Schema(description = "累计已退实付金额，单位元")
    private BigDecimal refundedAmount;
}
