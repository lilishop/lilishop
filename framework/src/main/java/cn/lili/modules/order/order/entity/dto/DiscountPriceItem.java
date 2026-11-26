package cn.lili.modules.order.order.entity.dto;

import cn.lili.common.enums.PromotionTypeEnum;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Builder;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.math.BigDecimal;

/**
 * 成交优惠来源与减免金额快照，随商品项、订单及交易价格明细保存。
 * 减免金额使用十进制元金额，JSON继续输出数字；历史缺失或null金额不在此对象中擅自补写。
 *
 * @author liushuai(liushuai711 @ gmail.com)
 * @version v4.0
 * @Description:
 *
 * @since 2022/12/23 14:52
 */
@Builder
@Data
@NoArgsConstructor
@AllArgsConstructor
public class DiscountPriceItem {


    @Schema(description = "成交促销类型，对应PromotionTypeEnum；已退役类型的历史记录读取为null")
    private PromotionTypeEnum promotionTypeEnum;

    @Schema(description = "优惠来源记录ID，对应promotionTypeEnum指定的活动或会员记录")
    private String promotionId;

    @Schema(description = "成交减免金额快照，单位元；保存实际分摊结果，不随活动规则变化重算；历史记录可为空")
    private BigDecimal discountPrice;

    @Schema(description = "优惠所属商品ID，对应li_goods.id")
    private String goodsId;

    @Schema(description = "优惠所属SKU ID，对应li_goods_sku.id")
    private String skuId;


    @Schema(description = "活动子类型快照，FULL_COUNT_MINUS表示满件减钱；历史记录可为空")
    private String activityType;

    @Schema(description = "成交命中阶梯的规则快照，如满3件减20元；活动后续调整不改变此记录")
    private String promotionRule;

    /**
     * 获取成交优惠名称，多件优惠使用子类型快照，兼容没有快照的历史记录。
     *
     * @return 优惠名称
     */
    public String getPromotionName() {
        if ("FULL_COUNT_MINUS".equals(activityType)) {
            return "多件优惠";
        }
        return promotionTypeEnum == null ? "历史优惠" : promotionTypeEnum.description();
    }
}
