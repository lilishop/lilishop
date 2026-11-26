package cn.lili.modules.order.cart.entity.vo;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.distribution.entity.dos.DistributionGoods;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.enums.DeliveryMethodEnum;
import cn.lili.modules.promotion.tools.PromotionTools;
import com.alibaba.fastjson2.annotation.JSONField;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;
import lombok.NoArgsConstructor;

import java.io.Serializable;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.Map;

/**
 * 购物车中的产品
 *
 * @author Chopper
 * @since 2020-03-24 10:33 上午
 */
@Data
@NoArgsConstructor
@EqualsAndHashCode(callSuper = true)
@Schema(description = "购物车sku信息")
public class CartSkuVO extends CartBase implements Serializable {


    private static final long serialVersionUID = -894598033321906974L;


    private String sn;
    /**
     * 对应的sku DO
     */
    private GoodsSku goodsSku;

    /**
     * 分销描述
     */
    private DistributionGoods distributionGoods;

    @Schema(description = "购买数量")
    private Integer num;

    @Schema(description = "购买时的成交价（元）")
    private BigDecimal purchasePrice;

    @Schema(description = "小计（元）")
    private BigDecimal subTotal;

    @Schema(description = "单价（元）")
    private BigDecimal utilPrice;
    /**
     * 是否选中，要去结算 0:未选中 1:已选中，默认
     */
    @Schema(description = "是否选中，要去结算")
    private Boolean checked;

    @Schema(description = "是否免运费")
    private Boolean isFreeFreight;

    @Schema(description = "是否失效 ")
    private Boolean invalid;

    @Schema(description = "购物车商品错误消息")
    private String errorMessage;

    @Schema(description = "是否可配送")
    private Boolean isShip;

    @Schema(description = "拼团id 如果是拼团购买 此值为拼团活动id，" +
            "当pintuanId为空，则表示普通购买（或者拼团商品，单独购买）")
    private String pintuanId;

    @Schema(description = "砍价ID")
    private String kanjiaId;

    @Schema(description = "积分兑换ID")
    private String pointsId;

    @Schema(description = "积分购买 积分数量")
    private Long point;

    @Schema(description = "商品促销活动集合，key 为 促销活动类型，value 为 促销活动实体信息 ")
    private Map<String, Object> promotionMap;

    /**
     * 购物车类型
     */
    @Schema(description = "购物车类型")
    private CartTypeEnum cartType;

    /**
     * 配送方式
     */
    @Schema(description = "配送方式")
    private String deliveryMethod;

    /**
     * 在构造器里初始化促销列表，规格列表
     */
    public CartSkuVO(GoodsSku goodsSku) {
        this.goodsSku = goodsSku;
        if (goodsSku.getUpdateTime() == null) {
            this.goodsSku.setUpdateTime(goodsSku.getCreateTime());
        }
        this.checked = true;
        this.invalid = false;
        //默认时间为0，让系统为此商品更新缓存
        this.errorMessage = "";
        this.isShip = true;
        this.purchasePrice = Boolean.TRUE.equals(goodsSku.getPromotionFlag()) && goodsSku.getPromotionPrice() != null ? goodsSku.getPromotionPrice() : goodsSku.getPrice();
        this.isFreeFreight = false;
        this.utilPrice = this.purchasePrice;
        this.setStoreId(goodsSku.getStoreId());
        this.setStoreName(goodsSku.getStoreName());
    }

    /**
     * 在构造器里初始化促销列表，规格列表
     */
    public CartSkuVO(GoodsSku goodsSku, Map<String, Object> promotionMap) {
        this(goodsSku);
        if (promotionMap != null && !promotionMap.isEmpty()) {
            this.promotionMap = promotionMap;
        }
    }

    public void rebuildBySku(GoodsSku goodsSku) {
        this.goodsSku = goodsSku;
        this.purchasePrice = Boolean.TRUE.equals(goodsSku.getPromotionFlag()) && goodsSku.getPromotionPrice() != null ? goodsSku.getPromotionPrice() : goodsSku.getPrice();
        this.utilPrice = this.purchasePrice;

        //计算购物车小计
        this.subTotal = (this.purchasePrice == null || this.getNum() == null) ? BigDecimal.ZERO
                : CurrencyUtil.scaleMoney(CurrencyUtil.mulDecimal(this.purchasePrice, BigDecimal.valueOf(this.getNum())), RoundingMode.HALF_UP);
        this.setStoreId(goodsSku.getStoreId());
        this.setStoreName(goodsSku.getStoreName());
    }

    public Map<String, Object> getPromotionMap() {
        return PromotionTools.filterInvalidPromotionsMap(this.promotionMap);
    }

    @JSONField(serialize = false)
    public Map<String, Object> getNotFilterPromotionMap() {
        return this.promotionMap;
    }
}
