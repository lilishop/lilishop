package cn.lili.modules.payment.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 支付成功页安全商品摘要，仅返回买家展示所需字段，不暴露成本价与内部参数。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@Data
public class PaymentSuccessGoodsVO {
    @Schema(description = "li_goods_sku.id，商品详情跳转使用的SKU ID")
    private String id;
    @Schema(description = "li_goods.id，同一商品的多个SKU按此ID去重")
    private String goodsId;
    @Schema(description = "商品名称")
    private String goodsName;
    @Schema(description = "商品缩略图地址")
    private String thumbnail;
    @Schema(description = "商品当前售价（元），成交价格仍以下单服务端计算为准")
    private BigDecimal price;
    @Schema(description = "当前有效单品促销价（元），无活动时为空")
    private BigDecimal promotionPrice;
    @Schema(description = "店铺名称")
    private String storeName;
    @Schema(description = "是否自营商品")
    private Boolean selfOperated;
    @Schema(description = "展示销量，包含虚拟销量，单位件")
    private Integer buyCount;
    @Schema(description = "商品SKU当前库存，单位件，仅用于管理端选品状态提示")
    private Integer quantity;
    @Schema(description = "当前是否可推荐：上架、审核通过、未删除且库存大于0")
    private Boolean available;
}
