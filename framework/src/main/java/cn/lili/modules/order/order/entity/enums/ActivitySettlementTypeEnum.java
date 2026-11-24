package cn.lili.modules.order.order.entity.enums;

/**
 * 流水活动结算来源，单笔流水只对应一种结算类型，与可叠加的商品促销标签分开保存。
 * NONE无活动结算，POINTS积分商品，KANJIA砍价商品，LOTTERY抽奖实物；随首次付款或奖品收货流水冻结。
 * 退款沿用原付款类型，不按当前活动或商品配置重算；LOTTERY不支持在线退款。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
public enum ActivitySettlementTypeEnum {
    /** 无活动结算，不按普通促销标签推断活动金额。 */
    NONE("无活动结算"),
    /** 积分商品的约定商家结算金额。 */
    POINTS("积分商品"),
    /** 砍价商品的约定商家结算金额。 */
    KANJIA("砍价商品"),
    /** 抽奖商品按中奖售价由平台承担，确认收货时入账。 */
    LOTTERY("抽奖商品");

    private final String description;

    /**
     * 初始化活动结算类型展示名称。
     *
     * @param description 中文业务名称
     */
    ActivitySettlementTypeEnum(String description) { this.description = description; }

    /**
     * 获取流水和导出的可读业务名称。
     *
     * @return 中文活动结算类型名称
     */
    public String description() { return description; }

    /**
     * 从订单主类型确定唯一结算来源，不解析可叠加的商品促销标签。
     *
     * @param orderPromotionType 订单主促销类型，普通、空值或组合标签均无约定活动结算
     * @return 明确的单一结算类型
     */
    public static ActivitySettlementTypeEnum fromOrderPromotion(String orderPromotionType) {
        if ("POINTS".equals(orderPromotionType)) return POINTS;
        if ("KANJIA".equals(orderPromotionType)) return KANJIA;
        if ("LOTTERY".equals(orderPromotionType)) return LOTTERY;
        return NONE;
    }
}
