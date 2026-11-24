package cn.lili.modules.order.order.entity.enums;

import cn.lili.common.utils.StringUtils;

import java.util.Arrays;
import java.util.EnumSet;

/**
 * 订单促销类型枚举
 *
 * @author Chopper
 * @since 2020/11/17 7:28 下午
 */
public enum OrderPromotionTypeEnum {

    /**
     * 普通订单
     */
    NORMAL,
    /**
     * 赠品订单
     */
    GIFT,
    /**
     * 拼团订单
     */
    PINTUAN,
    /**
     * 积分订单
     */
    POINTS,
    /**
     * 砍价订单
     */
    KANJIA,
    /**
     * 抽奖奖品订单及其结算流水，用户实付0，提交地址后待发货，收货后平台按中奖售价结算。
     */
    LOTTERY;

    /**
     * 判断促销类型是否有效
     * @param typeEnumValue
     * @return
     */
    public static boolean isValid(String typeEnumValue) {
        if (StringUtils.isBlank(typeEnumValue)) {
            return false;
        }
        return Arrays.stream(OrderPromotionTypeEnum.values()).anyMatch(c -> c.name().equals(typeEnumValue));
    }

    /**
     * 判断订单类型是否可售后
     * GIFT、POINTS、KANJIA 不走订单售后；LOTTERY 使用独立领奖流程，不产生普通订单售后。
     * @return true 可售后 false 不可售后
     */
    public static boolean isCanAfterSale(String orderPromotionType) {
        if (!isValid(orderPromotionType)) {
            return true;
        }
        EnumSet<OrderPromotionTypeEnum> noAfterSale = EnumSet.of(OrderPromotionTypeEnum.GIFT, OrderPromotionTypeEnum.POINTS, OrderPromotionTypeEnum.KANJIA, OrderPromotionTypeEnum.LOTTERY);
        return !noAfterSale.contains(OrderPromotionTypeEnum.valueOf(orderPromotionType));
    }
}
