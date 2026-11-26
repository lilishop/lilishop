package cn.lili.modules.goods.entity.dto;

import cn.lili.common.validation.EnumValue;
import cn.lili.modules.goods.entity.enums.GoodsSalesModeEnum;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.validation.Valid;
import jakarta.validation.constraints.*;
import lombok.*;
import org.hibernate.validator.constraints.Length;

import java.io.Serializable;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * 商品操作DTO
 *
 * @author pikachu
 * @since 2020-02-24 19:27:20
 */
@Data
@ToString
@NoArgsConstructor
@AllArgsConstructor
@Builder
public class GoodsOperationDTO implements Serializable {

    private static final long serialVersionUID = -509667581371776913L;

    @Schema(description = "商品id", hidden = true)
    private String goodsId;

    @Schema(description = "商品价格（元）", requiredMode = Schema.RequiredMode.REQUIRED)
    @NotNull(message = "商品价格不能为空")
    @Min(value = 0, message = "商品价格不能为负数")
    @Max(value = 99999999, message = "商品价格不能超过99999999")
    private BigDecimal price;

    @Schema(description = "分类path")
    private String categoryPath;

    @Schema(description = "店铺分类id", requiredMode = Schema.RequiredMode.REQUIRED)
    @Size(max = 200, message = "选择了太多店铺分类")
    private String storeCategoryPath;

    @Schema(description = "品牌id")
    @Min(value = 0, message = "品牌值不正确")
    private String brandId;

    @Schema(description = "商品名称", requiredMode = Schema.RequiredMode.REQUIRED)
    @NotEmpty(message = "商品名称不能为空")
    @Length(max = 50, message = "商品名称不能超过50个字符")
    private String goodsName;

    @Schema(description = "SPU编码，前端进入发布页时生成并随表单提交，为空时后端兜底生成")
    private String spuSn;

    @Schema(description = "详情")
    private String intro;

    @Schema(description = "商品移动端详情")
    private String mobileIntro;

    @Schema(description = "库存")
    @Min(value = 0, message = "库存不能为负数")
    @Max(value = 99999999, message = "库存不能超过99999999")
    private Integer quantity;

    @Schema(description = "是否立即发布")
    private Boolean release;

    @Schema(description = "是否是推荐商品")
    private Boolean recommend;

    /**
     * 商品参数三态：
     * <ul>
     *   <li>非空数组：写入该 JSON，并按解析结果重建倒排表</li>
     *   <li>空数组 {@code []}：写入 {@code "[]"}，并清空该商品的倒排行</li>
     *   <li>缺字段 / {@code null}：不更新 {@code li_goods.params}，倒排表保持原样（不是清空）</li>
     * </ul>
     */
    @Schema(description = "商品参数。非空数组写入 JSON 并重建倒排；空数组 [] 写入 \"[]\" 并清空倒排；缺字段/null 表示本次不更新参数")
    private List<GoodsParamsItemDTO> goodsParamsDTOList;

    @Schema(description = "商品图片")
    private List<String> goodsGalleryList;

    @Schema(description = "运费模板id,不需要运费模板时值是0", requiredMode = Schema.RequiredMode.REQUIRED)
    @NotNull(message = "运费模板不能为空，没有运费模板时，传值0")
    @Min(value = 0, message = "运费模板值不正确")
    private String templateId;

    @Schema(description = "卖点")
    private String sellingPoint;

    /**
     * 销售模式兼容字段，发品请求统一按 RETAIL（零售）处理。
     * @see cn.lili.modules.goods.entity.enums.GoodsSalesModeEnum
     */
    @Schema(description = "销售模式（兼容字段，固定零售）", allowableValues = "RETAIL")
    @Builder.Default
    private String salesModel = GoodsSalesModeEnum.RETAIL.name();

    @Schema(description = "是否有规格", hidden = true)
    private String haveSpec;

    @Schema(description = "商品单位", requiredMode = Schema.RequiredMode.REQUIRED)
    @NotEmpty(message = "商品单位不能为空")
    private String goodsUnit;

    @Schema(description = "商品描述")
    private String info;

    @Schema(description = "是否重新生成sku数据")
    @Builder.Default
    private Boolean regeneratorSkuFlag = true;

    /**
     * @see cn.lili.modules.goods.entity.enums.GoodsTypeEnum
     */
    @Schema(description = "商品类型")
    @EnumValue(strValues = {"PHYSICAL_GOODS", "VIRTUAL_GOODS", "E_COUPON", "APPOINTMENT_GOODS"}, message = "商品类型参数值错误")
    private String goodsType;

    /**
     * 商品视频
     */
    @Schema(description = "商品视频")
    private String goodsVideo;


    @Schema(description = "sku列表")
    @Valid
    private List<Map<String, Object>> skuList;

    @Schema(description = "是否为商品模版")
    @Builder.Default
    private Boolean goodsTemplateFlag = false;

    @Schema(description = "注意事项")
    private String needingAttention;


    @Schema(description = "是否为年度客户专属")
    private Boolean annualFeeExclusive;

    @Schema(description = "浏览权限")
    private String browsePermissions;

    @Schema(description = "预约商品设置（发品）")
    private Map<String, Object> appointmentSettings;

    @Schema(description = "预约时段模板（发品）")
    private Map<String, Object> appointmentSlotTemplate;

    /** 返回统一的零售模式，避免旧请求恢复已下线的销售方式。 */
    public String getSalesModel() {
        return GoodsSalesModeEnum.RETAIL.name();
    }

    public String getGoodsName() {
        //对商品对名称做一个极限处理。这里没有用xss过滤是因为xss过滤为全局过滤，影响很大。
        // 业务中，全局代码中只有商品名称不能拥有英文逗号，是由于商品名称存在一个数据库联合查询，结果要根据逗号分组
        return goodsName.replace(",", "");
    }

    public GoodsOperationDTO(GoodsImportDTO goodsImportDTO) {
        this.price = goodsImportDTO.getPrice();
        this.goodsName = goodsImportDTO.getGoodsName();
        this.intro = goodsImportDTO.getIntro();
        this.mobileIntro = goodsImportDTO.getIntro();
        this.quantity = goodsImportDTO.getQuantity();
        this.goodsGalleryList = goodsImportDTO.getGoodsGalleryList();
        this.templateId = goodsImportDTO.getTemplate();
        this.sellingPoint = goodsImportDTO.getSellingPoint();
        this.salesModel = GoodsSalesModeEnum.RETAIL.name();
        this.goodsUnit = goodsImportDTO.getGoodsUnit();
        this.goodsType = GoodsTypeEnum.PHYSICAL_GOODS.name();
        this.release = goodsImportDTO.getRelease();
        this.recommend = false;

        Map<String, Object> map = new HashMap<>();
        map.put("sn", goodsImportDTO.getSn());
        map.put("price", goodsImportDTO.getPrice());
        map.put("cost", goodsImportDTO.getCost());
        map.put("weight", goodsImportDTO.getWeight());
        map.put("quantity", goodsImportDTO.getQuantity());
        map.put(goodsImportDTO.getSkuKey(), goodsImportDTO.getSkuValue());
        map.put("images", goodsImportDTO.getImages());

        List<Map<String, Object>> skuList = new ArrayList<>();
        skuList.add(map);
        this.skuList = skuList;

    }
}
