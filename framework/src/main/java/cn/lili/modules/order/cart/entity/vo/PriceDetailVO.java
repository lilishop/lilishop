package cn.lili.modules.order.cart.entity.vo;

import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.io.Serializable;
import java.math.BigDecimal;

/**
 * 订单价格详情
 *
 * @author Chopper
 * @since 2020-04-01 10:42 上午
 */
@Data
public class PriceDetailVO implements Serializable {

    private static final long serialVersionUID = -960537582096338500L;

    @Schema(description = "商品总金额，单位元，来自价格明细goodsPrice")
    private BigDecimal originalPrice;

    @Schema(description = "配送费，单位元")
    private BigDecimal freight;

    @Schema(description = "活动优惠金额，单位元，不包含另记的优惠券抵扣")
    private BigDecimal discountPrice;

    @Schema(description = "支付积分数量，单位分值，不是现金金额")
    private Long payPoint;

    @Schema(description = "现金实付金额，单位元，来自价格明细flowPrice")
    private BigDecimal finalePrice;


    /**
     * 从十进制价格明细构建展示金额，不经过浮点转换。
     *
     * @param dto 已完成计算的价格明细
     */
    public PriceDetailVO(PriceDetailDTO dto) {
        this.freight = dto.getFreightPrice();
        this.finalePrice = dto.getFlowPrice();
        this.discountPrice = dto.getDiscountPrice();
        this.payPoint = dto.getPayPoint();
        this.originalPrice = dto.getGoodsPrice();
    }

    /**
     * 创建空展示对象，供JSON框架及调用方填充。
     */
    public PriceDetailVO() {

    }
}
