package cn.lili.modules.promotion.entity.vos.kanjia;

import cn.lili.modules.goods.entity.dos.GoodsSku;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 砍价商品视图对象
 *
 * @author paulG
 * @date 2021/1/13
 **/
@Data
public class KanjiaActivityGoodsVO {

    @Schema(description = "商品规格详细信息")
    private GoodsSku goodsSku;

    @Schema(description = "最低购买金额（元）")
    private BigDecimal purchasePrice;

    public BigDecimal getPurchasePrice() {
        if (purchasePrice != null && purchasePrice.compareTo(BigDecimal.ZERO) < 0) {
            return BigDecimal.ZERO;
        }
        return purchasePrice;
    }

    @Schema(description = "活动库存")
    private Integer stock;

}
