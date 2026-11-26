package cn.lili.modules.order.trade.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.io.Serializable;

/**
 * 预存款充值记录查询条件
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
@Data
@Schema(description = "预存款充值记录查询条件")
@AllArgsConstructor
@NoArgsConstructor
public class RechargeQueryVO implements Serializable {


    private static final long serialVersionUID = 318396158590640917L;

    /**
     * 充值订单编号
     */
    @Schema(description = "充值订单编号")
    private String rechargeSn;

    /**
     * 客户ID
     */
    @Schema(description = "客户Id")
    private String memberId;
    /**
     * 客户名称
     */
    @Schema(description = "客户名称")
    private String memberName;
    /**
     * 充值时间
     */
    @Schema(description = "充值开始时间")
    private String startDate;

    /**
     * 充值时间
     */
    @Schema(description = "充值结束时间")
    private String endDate;

    @Schema(description = "支付状态，取值参考 PayStatusEnum：PAID-已付款、UNPAID-未付款、CANCEL-已取消")
    private String payStatus;

}