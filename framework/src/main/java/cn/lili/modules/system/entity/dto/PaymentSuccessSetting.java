package cn.lili.modules.system.entity.dto;

import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.validation.constraints.*;
import lombok.Data;

import java.util.ArrayList;
import java.util.List;

/**
 * 支付成功页统一配置，分别管理商品推荐与支付后推广；不存储订单或统计流水。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
@Data
public class PaymentSuccessSetting {
    @NotNull
    @Schema(description = "是否展示推荐商品，未配置时保留自动推荐")
    private Boolean goodsEnabled = true;
    @NotBlank
    @Size(max = 20)
    @Schema(description = "推荐区域标题，最多20字")
    private String goodsTitle = "为你推荐";
    @NotNull
    @Pattern(regexp = "MANUAL|AUTO")
    @Schema(description = "选品方式：MANUAL手动选品、AUTO自动选品")
    private String goodsSource = "AUTO";
    @NotNull
    @Pattern(regexp = "SALES|NEW")
    @Schema(description = "自动排序：SALES销量倒序、NEW商品创建时间倒序")
    private String goodsSort = "NEW";
    @NotNull
    @Schema(description = "展示数量，仅允许4、6、8、12个，同一商品ID只展示一个SKU")
    private Integer goodsLimit = 12;
    @NotNull
    @Schema(description = "是否按li_order_item.goods_id排除本次支付已购买商品")
    private Boolean excludePurchased = true;
    @Size(max = 64)
    @Schema(description = "自动选品的li_category.id，空值表示不限平台分类")
    private String categoryId;
    @Size(max = 64)
    @Schema(description = "旧版单店铺li_store.id，仅storeIds未提供时兼容读取，保存后转换为storeIds")
    private String storeId;
    @Size(max = 50)
    @Schema(description = "自动选品的li_store.id列表，最多50家，任一家匹配即可；空列表表示不限店铺，未提供时兼容旧storeId")
    private List<@NotBlank @Size(max = 64) String> storeIds;
    @NotNull
    @Size(max = 50)
    @Schema(description = "手动选品li_goods_sku.id列表，最多50个，按列表顺序展示")
    private List<@NotBlank @Size(max = 64) String> skuIds = new ArrayList<>();
    @NotNull
    @Schema(description = "是否开启推广卡片，默认关闭；不影响推荐商品开关")
    private Boolean promotionEnabled = false;
    @Size(max = 1000)
    @Schema(description = "推广图片HTTP或HTTPS地址，开启时必填，用于移动端横向卡片")
    private String image;
    @Positive
    @Schema(description = "推广开始时间，Unix毫秒时间戳，北京时间展示；新设或调整时须晚于当前时间，已开启且未结束活动可保留原区间；包含此时刻")
    private Long startTime;
    @Positive
    @Schema(description = "推广结束时间，Unix毫秒时间戳，北京时间展示；不包含此时刻，须晚于开始时间；新设或调整时须晚于当前时间，关闭活动可保留原区间")
    private Long endTime;
    @NotNull
    @Pattern(regexp = "COUPON_CENTER|GOODS|SPECIAL|COUPON_PACKAGE|SECKILL|PINTUAN|CATEGORY|STORE|ARTICLE|OTHER")
    @Schema(description = "装修公共选择器目标：商品、分类、店铺、文章、专题及OTHER固定入口；兼容原领券中心、券包、秒杀及拼团类型，不允许任意外链")
    private String targetType = "COUPON_CENTER";
    @Size(max = 64)
    @Schema(description = "目标ID：GOODS对应li_goods_sku，CATEGORY对应li_category，STORE对应li_store，ARTICLE对应li_article，SPECIAL对应li_page_data，COUPON_PACKAGE对应li_coupon_activity；OTHER为装修固定入口代码")
    private String targetId;
}
