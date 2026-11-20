package cn.lili.modules.payment.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;

/**
 * 支付成功页服务端视图，未确认支付时不返回推广及已购商品相关信息。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@Data
public class PaymentSuccessViewVO {
    @Schema(description = "支付状态：PENDING待确认、PAID已支付、CLOSED已关闭；不根据前端回调授予成功状态")
    private String status = "PENDING";
    @Schema(description = "本次支付的订单实付总额快照，单位元，包含运费，未确认支付时为0")
    private BigDecimal amount = BigDecimal.ZERO;
    @Schema(description = "服务端记录的支付方式：WECHAT、ALIPAY、WALLET等")
    private String paymentMethod;
    @Schema(description = "商品推荐区域标题")
    private String goodsTitle;
    @Schema(description = "通过选品规则的商品列表，按配置排序，同一商品只展示一次")
    private List<PaymentSuccessGoodsVO> goods = new ArrayList<>();
    @Schema(description = "通过支付、活动时间、金额及目标状态校验的推广卡片，不符合条件时为空")
    private PaymentSuccessPromotionVO promotion;
}
