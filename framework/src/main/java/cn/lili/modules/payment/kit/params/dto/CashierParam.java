package cn.lili.modules.payment.kit.params.dto;

import java.math.BigDecimal;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.utils.StringUtils;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.ToString;

import java.util.Date;
import java.util.List;

/**
 * 支付参数
 *
 * @author Chopper
 * @since 2021-01-25 19:09
 */
@Data
@ToString
public class CashierParam {

    static final Long MAX_DETAIL_LENGTH = 30L;

    @Schema(description = "服务端应付金额，单位元；微信下单须精确换算为整数分")
    private BigDecimal price;

    @Schema(description = "支付title")
    private String title;

    @Schema(description = "支付详细描述")
    private String detail;

    @Schema(description = "订单sn集合")
    private String orderSns;

    @Schema(description = "支持支付方式")
    private List<String> support;


    @Schema(description = "订单创建时间")
    private Date createTime;

    @Schema(description = "支付自动结束时间")
    private Long autoCancel;

    @Schema(description = "客户钱包可用余额，单位元；钱包主体未迁移时在读取边界转换")
    private BigDecimal walletValue;

    @Schema(description = "订单促销类型(NORMAL/PINTUAN等)")
    private String orderPromotionType;

    public String getDetail() {
        if (CharSequenceUtil.isEmpty(detail)) {
            return "清单详细";
        }
        return StringUtils.filterSpecialChart(StringUtils.sub(detail, 30));
    }
}
