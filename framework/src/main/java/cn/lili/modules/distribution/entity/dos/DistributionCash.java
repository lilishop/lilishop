package cn.lili.modules.distribution.entity.dos;

import cn.lili.modules.wallet.entity.enums.WithdrawStatusEnum;
import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.EqualsAndHashCode;
import lombok.NoArgsConstructor;
import org.springframework.data.annotation.CreatedDate;
import org.springframework.format.annotation.DateTimeFormat;

import java.math.BigDecimal;
import java.util.Date;

/**
 * 分销佣金
 *
 * @author pikachu
 * @since 2020-03-14 23:04:56
 */
@Data
@TableName("li_distribution_cash")
@Schema(description = "分销佣金")
@NoArgsConstructor
@AllArgsConstructor
@EqualsAndHashCode(callSuper = false)
public class DistributionCash extends BaseEntity {


    private static final long serialVersionUID = -233580160480894288L;

    @Schema(description = "分销佣金sn")
    private String sn;

    @Schema(description = "分销员id")
    private String distributionId;

    @Schema(description = "分销员名称")
    private String distributionName;

    @Schema(description = "分销佣金，单位元")
    private BigDecimal price;

    @CreatedDate
    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @DateTimeFormat(pattern = "yyyy-MM-dd HH:mm:ss")
    @Schema(description = "支付时间")
    private Date payTime;

    @Schema(description = "状态")
    private String distributionCashStatus;


    @Schema(description = "客户姓名")
    private String name;
    @Schema(description = "身份证号")
    private String idNumber;
    @Schema(description = "结算银行开户行名称")
    private String settlementBankAccountName;
    @Schema(description = "结算银行开户账号")
    private String settlementBankAccountNum;
    @Schema(description = "结算银行开户支行名称")
    private String settlementBankBranchName;

    public DistributionCash(String sn, BigDecimal price, Distribution distribution) {
        this.sn = sn;
        this.distributionId = distribution.getId();
        this.price = price;
        this.distributionCashStatus = WithdrawStatusEnum.APPLY.name();
        this.distributionName = distribution.getMemberName();
    }
}