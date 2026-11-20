package cn.lili.modules.payment.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

/**
 * 服务端核验后允许展示的推广内容与内部跳转目标，不携带后台配置及价格资格参数。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@Data
public class PaymentSuccessPromotionVO {
    @Schema(description = "推广图片地址")
    private String image;
    @Schema(description = "商城内目标类型：GOODS、CATEGORY、STORE、ARTICLE、SPECIAL、OTHER；兼容COUPON_CENTER、COUPON_PACKAGE、SECKILL、PINTUAN")
    private String targetType;
    @Schema(description = "商城内跳转目标ID，含义由targetType确定")
    private String targetId;
    @Schema(description = "服务端确认的目标名称，用于文章页面标题，不作为推广卡片文案展示")
    private String targetName;
    @Schema(description = "GOODS目标对应li_goods.id，用于商品详情页跳转")
    private String goodsId;
}
