package cn.lili.modules.order.cart.render.util;

import cn.hutool.core.map.MapUtil;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.promotion.support.SingleReductionSupport;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.LinkedHashMap;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.order.entity.dto.DiscountPriceItem;
import lombok.extern.slf4j.Slf4j;

import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * 促销优惠的十进制分摊计算，保留既有舍入、尾差、平台券累计及组合活动规则。
 * 分摊参数、价格明细、中间值及优惠快照全程使用十进制，不回转浮点。
 *
 * @author paulG
 * @since 2020/8/21
 */
@Slf4j
public class PromotionPriceUtil {

    /**
     * 按原口径分摊优惠：普通活动比例保留四位、每项优惠保留两位，最后一项承接尾差。
     * 单品立减组合现金券仍按剩余预算向下取整，避免抵扣超过当前净额；不调整历史平台券累计公式。
     *
     * @param tradeDTO           交易DTO
     * @param skuPromotionDetail 参与活动SKU ID与分摊基数，金额单位元，按传入迭代顺序分配尾差
     * @param discountPrice      需要分发的优惠金额，单位元
     * @param promotionTypeEnum  促销类型
     * @param activityId         活动或优惠券ID，保存到成交优惠快照
     */
    public static void recountPrice(TradeDTO tradeDTO, Map<String, BigDecimal> skuPromotionDetail, BigDecimal discountPrice,
                                    PromotionTypeEnum promotionTypeEnum, String activityId) {

        // sku 促销信息非空判定
        if (skuPromotionDetail == null || skuPromotionDetail.isEmpty()) {
            return;
        }

        if ((promotionTypeEnum == PromotionTypeEnum.COUPON || promotionTypeEnum == PromotionTypeEnum.PLATFORM_COUPON)
                && tradeDTO.getCheckedSkuList().stream().anyMatch(sku -> SingleReductionSupport.hasDiscount(sku.getPriceDetailDTO()))) {
            recountSingleReductionCoupon(tradeDTO, skuPromotionDetail, discountPrice, promotionTypeEnum, activityId);
            return;
        }
        //计算总金额
        BigDecimal totalPrice = BigDecimal.ZERO;
        for (BigDecimal value : skuPromotionDetail.values()) {
            totalPrice = CurrencyUtil.scaleMoney(totalPrice.add(value), RoundingMode.HALF_UP);
        }

        // 保留历史封顶及各类型字段写入顺序；本批仅迁移金额表示，不改变超额优惠的业务处理。
        if (discountPrice.compareTo(totalPrice) > 0) {
            discountPrice = totalPrice;

            for (String skuId : skuPromotionDetail.keySet()) {

                //获取对应商品进行计算
                for (CartSkuVO cartSkuVO : tradeDTO.getSkuList()) {

                    if (cartSkuVO.getGoodsSku().getId().equals(skuId)) {
                        //优惠券金额，则计入优惠券 ，其他则计入总的discount price
                        if (promotionTypeEnum == PromotionTypeEnum.COUPON) {
                            cartSkuVO.getPriceDetailDTO().setCouponPrice(cartSkuVO.getPriceDetailDTO().getGoodsPrice());
                        } else {
                            cartSkuVO.getPriceDetailDTO().setDiscountPrice(cartSkuVO.getPriceDetailDTO().getGoodsPrice());
                        }
                    }
                }
            }
        }

        //获取购物车信息
        List<CartSkuVO> skuVOList = tradeDTO.getSkuList();

        // 获取map分配sku的总数，如果是最后一个商品分配金额，则将金额从百分比改为总金额扣减，避免出现小数除不尽
        AtomicInteger count = new AtomicInteger(skuPromotionDetail.size());

        //已优惠金额
        AtomicReference<BigDecimal> deducted = new AtomicReference<>(BigDecimal.ZERO);

        for (String skuId : skuPromotionDetail.keySet()) {

            //获取对应商品进行计算

            BigDecimal finalDiscountPrice = discountPrice;
            BigDecimal finalTotalPrice = totalPrice;
            skuVOList.stream().filter(l -> l.getGoodsSku().getId().equals(skuId)).findFirst().ifPresent(cartSkuVO -> {
                //sku 优惠金额
                BigDecimal skuDiscountPrice;
                count.getAndDecrement();

                //非最后一个商品，则按照比例计算
                if (count.get() > 0) {
                    //商品金额占比
                    BigDecimal point = allocationRatio(cartSkuVO.getPriceDetailDTO().getGoodsPrice(), finalTotalPrice);
                    //商品优惠金额
                    skuDiscountPrice = CurrencyUtil.scaleMoney(finalDiscountPrice.multiply(point), RoundingMode.HALF_UP);
                    //累加已优惠金额
                    deducted.set(CurrencyUtil.scaleMoney(deducted.get().add(skuDiscountPrice), RoundingMode.HALF_UP));
                }
                // 如果是最后一个商品 则减去之前优惠的金额来进行计算
                else {
                    skuDiscountPrice = CurrencyUtil.scaleMoney(finalDiscountPrice.subtract(deducted.get()), RoundingMode.HALF_UP);
                }

                calculateCartSkuPromotionsPrice(cartSkuVO, skuDiscountPrice, promotionTypeEnum, activityId);
            });

        }

        calculateNotEnoughPromotionsPrice(skuVOList, skuPromotionDetail, discountPrice, totalPrice, promotionTypeEnum, activityId);

    }


    /**
     * 单品立减组合的现金券按剩余商品金额分摊到分，减免封顶，不将原价当分摊权重。
     * 逐项消耗预算，最后一项承接尾差；单品优惠和优惠券分别记账，退款读取成交实付与明细。
     *
     * @param trade 当前交易
     * @param eligible 券适用SKU与本次净额
     * @param amount 券减免金额（元）
     * @param type 店铺券或平台券
     * @param activityId 券ID
     */
    private static void recountSingleReductionCoupon(TradeDTO trade, Map<String, BigDecimal> eligible,
                                                     BigDecimal amount, PromotionTypeEnum type, String activityId) {
        Map<CartSkuVO, BigDecimal> budgets = new LinkedHashMap<>();
        for (CartSkuVO sku : trade.getCheckedSkuList()) {
            if (!eligible.containsKey(sku.getGoodsSku().getId())) continue;
            PriceDetailDTO price = sku.getPriceDetailDTO();
            // 旧add先落位第一个金额，再加入第二个金额，旧缓存包含不足一分的值时也保留此顺序。
            BigDecimal existingDiscount = CurrencyUtil.scaleMoney(price.getDiscountPrice(), RoundingMode.HALF_UP);
            BigDecimal discounts = CurrencyUtil.scaleMoney(existingDiscount.add(price.getCouponPrice()), RoundingMode.HALF_UP);
            BigDecimal remaining = CurrencyUtil.scaleMoney(price.getGoodsPrice().subtract(discounts),
                    RoundingMode.HALF_UP).max(BigDecimal.ZERO);
            BigDecimal budget = remaining.min(eligible.get(sku.getGoodsSku().getId()))
                    .setScale(2, RoundingMode.DOWN);
            if (budget.signum() > 0) budgets.put(sku, budget);
        }
        BigDecimal total = budgets.values().stream().reduce(BigDecimal.ZERO, BigDecimal::add);
        BigDecimal remaining = amount.max(BigDecimal.ZERO).min(total);
        for (Map.Entry<CartSkuVO, BigDecimal> entry : budgets.entrySet()) {
            BigDecimal budget = entry.getValue();
            BigDecimal discount = remaining.multiply(budget).divide(total, 2, RoundingMode.DOWN);
            remaining = remaining.subtract(discount);
            total = total.subtract(budget);
            if (discount.signum() == 0) continue;
            CartSkuVO sku = entry.getKey();
            PriceDetailDTO price = sku.getPriceDetailDTO();
            if (type == PromotionTypeEnum.PLATFORM_COUPON) {
                price.setSiteCouponPrice(CurrencyUtil.scaleMoney(price.getSiteCouponPrice()
                        .add(discount), RoundingMode.HALF_UP));
            }
            price.setCouponPrice(CurrencyUtil.scaleMoney(price.getCouponPrice()
                    .add(discount), RoundingMode.HALF_UP));
            price.addDiscountPriceItem(DiscountPriceItem.builder().promotionTypeEnum(type).promotionId(activityId)
                    .skuId(sku.getGoodsSku().getId()).goodsId(sku.getGoodsSku().getGoodsId())
                    .discountPrice(discount).build());
        }
    }

    /**
     * 计算购物车商品优惠金额
     *
     * @param cartSkuVO         购物车商品
     * @param skuDiscountPrice  商品优惠金额
     * @param promotionTypeEnum 优惠类型
     * @param activityId        优惠活动id
     */
    private static void calculateCartSkuPromotionsPrice(CartSkuVO cartSkuVO, BigDecimal skuDiscountPrice, PromotionTypeEnum promotionTypeEnum,
                                                        String activityId) {
        //优惠券金额，则计入优惠券 ，其他则计入总的discount price
        if (promotionTypeEnum == PromotionTypeEnum.COUPON) {

            cartSkuVO.getPriceDetailDTO().setCouponPrice(CurrencyUtil.scaleMoney(cartSkuVO.getPriceDetailDTO().getCouponPrice()
                            .add(skuDiscountPrice), RoundingMode.HALF_UP));

            cartSkuVO.getPriceDetailDTO().addDiscountPriceItem(
                    DiscountPriceItem.builder()
                            .goodsId(cartSkuVO.getGoodsSku().getGoodsId())
                            .skuId(cartSkuVO.getGoodsSku().getId())
                            .discountPrice(skuDiscountPrice)
                            .promotionTypeEnum(PromotionTypeEnum.COUPON)
                            .promotionId(activityId)
                            .build()
            );

        } else if (promotionTypeEnum == PromotionTypeEnum.PLATFORM_COUPON) {

            cartSkuVO.getPriceDetailDTO().setSiteCouponPrice(CurrencyUtil.scaleMoney(cartSkuVO.getPriceDetailDTO().getCouponPrice()
                            .add(skuDiscountPrice), RoundingMode.HALF_UP));

            cartSkuVO.getPriceDetailDTO().setCouponPrice(CurrencyUtil.scaleMoney(CurrencyUtil.addDecimal(
                            cartSkuVO.getPriceDetailDTO().getCouponPrice(),
                            cartSkuVO.getPriceDetailDTO().getSiteCouponPrice()), RoundingMode.HALF_UP));


            cartSkuVO.getPriceDetailDTO().addDiscountPriceItem(
                    DiscountPriceItem.builder()
                            .goodsId(cartSkuVO.getGoodsSku().getGoodsId())
                            .skuId(cartSkuVO.getGoodsSku().getId())
                            .discountPrice(skuDiscountPrice)
                            .promotionTypeEnum(PromotionTypeEnum.PLATFORM_COUPON)
                            .promotionId(activityId)
                            .build()
            );

        } else {
            cartSkuVO.getPriceDetailDTO().setDiscountPrice(CurrencyUtil.scaleMoney(cartSkuVO.getPriceDetailDTO().getDiscountPrice()
                            .add(skuDiscountPrice), RoundingMode.HALF_UP));

            //目前剩余的只有满减金额活动。后续如果需要调整，这里建议传递活动类型进来
            cartSkuVO.getPriceDetailDTO().addDiscountPriceItem(
                    DiscountPriceItem.builder()
                            .goodsId(cartSkuVO.getGoodsSku().getGoodsId())
                            .skuId(cartSkuVO.getGoodsSku().getId())
                            .discountPrice(skuDiscountPrice)
                            .promotionTypeEnum(PromotionTypeEnum.FULL_DISCOUNT)
                            .promotionId(activityId)
                            .build()
            );
        }
    }

    /**
     * 保留普通优惠的历史余额再分配顺序及SKU数量对应的迭代上限。
     * 本批只迁移金额表示，不重新定义多活动净额封顶与平台券累计公式。
     *
     * @param skuVOList          获取购物车信息
     * @param skuPromotionDetail 参与活动的商品，以及商品总金额
     * @param discountPrice      需要分发的优惠金额
     * @param totalPrice         计算总金额
     * @param promotionTypeEnum  优惠类型
     * @param activityId         优惠活动id
     */
    private static void calculateNotEnoughPromotionsPrice(List<CartSkuVO> skuVOList, Map<String, BigDecimal> skuPromotionDetail, BigDecimal discountPrice,
                                                          BigDecimal totalPrice, PromotionTypeEnum promotionTypeEnum, String activityId) {
        // 特殊情况处理，如参与多个促销活动，部分商品在其他促销计算后的金额不足以满足与当前参与的促销活动的优惠金额
        // 但当前购物车内存在当前当前促销活动的其他商品且剩余金额也满足分摊不足商品的不足金额，则分摊到其他商品上
        // 满足当前促销的总优惠金额
        if (skuPromotionDetail == null || skuPromotionDetail.size() < 2) {
            return;
        }

        // clone skuPromotionDetail
        Map<String, BigDecimal> skuPromotionDetailClone = MapUtil.sortByValue(skuPromotionDetail, false);

        // 未满足优惠金额的商品
        long matchPromotionsZeroCount =
                skuVOList.stream().filter(l -> l.getPriceDetailDTO().getFlowPrice().signum() == 0 && skuPromotionDetailClone.containsKey(l.getGoodsSku().getId())).count();
        // 参与当前促销活动的商品
        long matchPromotionsCount = skuVOList.stream().filter(l -> skuPromotionDetailClone.containsKey(l.getGoodsSku().getId())).count();
        if (matchPromotionsZeroCount == matchPromotionsCount) {
            return;
        }
        // 分配到其他商品的优惠金额
        AtomicReference<BigDecimal> balance = new AtomicReference<>(BigDecimal.ZERO);
        StringBuilder lastSkuId = new StringBuilder();

        // 计数器
        int count = 0;


        // 检查是否有不满足优惠金额的商品
        filterEnoughSku(skuVOList, skuPromotionDetailClone, discountPrice, totalPrice, balance, lastSkuId, promotionTypeEnum, activityId);

        // 循环 优惠金额分摊，直到所有商品都满足优惠金额
        while (true) {
            // 如果还有剩余金额，则继续分摊
            if (balance.get().signum() > 0) {
                skuPromotionDetailClone.remove(lastSkuId.toString());
                BigDecimal lastDiscountPrice = CurrencyUtil.scaleMoney(discountPrice.subtract(
                        skuPromotionDetail.get(lastSkuId.toString())), RoundingMode.HALF_UP);
                BigDecimal lastTotalPrice = CurrencyUtil.scaleMoney(totalPrice.subtract(
                        skuPromotionDetail.get(lastSkuId.toString())), RoundingMode.HALF_UP);
                filterEnoughSku(skuVOList, skuPromotionDetailClone, lastDiscountPrice, lastTotalPrice, balance, lastSkuId, promotionTypeEnum, activityId);
            } else {
                break;
            }
            count++;

            // 防止死循环
            if (count > skuPromotionDetail.size()) {
                break;
            }
        }
    }


    /**
     * 按商品金额比例分摊剩余优惠并记录尾差，优惠超过商品可减金额时保留余额继续分摊。
     *
     * @param skuVOList 参与分摊的购物车商品列表
     * @param skuPromotionDetail 待分摊SKU与商品金额映射（元）
     * @param discountPrice 待分摊优惠金额（元）
     * @param totalPrice 参与分摊商品金额合计（元）
     * @param balance 尚未分摊的优惠余额（元）
     * @param lastSkuId 承接尾差的SKU ID
     * @param promotionTypeEnum 优惠来源类型
     * @param activityId 活动ID
     */
    private static void filterEnoughSku(List<CartSkuVO> skuVOList, Map<String, BigDecimal> skuPromotionDetail,
                                                   BigDecimal discountPrice, BigDecimal totalPrice,
                                                   AtomicReference<BigDecimal> balance, StringBuilder lastSkuId,
                                                   PromotionTypeEnum promotionTypeEnum, String activityId) {
        AtomicInteger count = new AtomicInteger(skuPromotionDetail.size());
        AtomicReference<BigDecimal> countPrice = new AtomicReference<>(BigDecimal.ZERO);
        for (String skuId : skuPromotionDetail.keySet()) {
            skuVOList.forEach(l -> {
                if (l.getGoodsSku().getId().equals(skuId)) {
                    count.getAndDecrement();

                    //商品金额占比
                    BigDecimal point = allocationRatio(l.getPriceDetailDTO().getGoodsPrice(), totalPrice);

                    //商品优惠金额
                    BigDecimal skuDiscountPrice;

                    if (count.get() > 0) {
                        //非最后一个商品，则按照比例计算
                        skuDiscountPrice = CurrencyUtil.scaleMoney(discountPrice.multiply(point), RoundingMode.HALF_UP);
                    } else {
                        // 如果是最后一个商品 则减去之前优惠的金额来进行计算
                        skuDiscountPrice = CurrencyUtil.scaleMoney(discountPrice.subtract(countPrice.get()), RoundingMode.HALF_UP);


                    }

                    if (balance.get().signum() > 0) {
                        // 分摊到其他商品： 其他商品原优惠金额 + 差额
                        calculateCartSkuPromotionsPrice(l, balance.get(), promotionTypeEnum, activityId);
                    }

                    // 如果商品优惠金额大于商品金额，则取商品金额。差额分摊到其他商品
                    if (skuDiscountPrice.compareTo(l.getPriceDetailDTO().getGoodsPrice()) > 0) {
                        balance.set(CurrencyUtil.scaleMoney(skuDiscountPrice.subtract(
                                l.getPriceDetailDTO().getGoodsPrice()), RoundingMode.HALF_UP));
                        lastSkuId.append(skuId);
                        skuDiscountPrice = l.getPriceDetailDTO().getGoodsPrice();
                    } else {
                        balance.set(BigDecimal.ZERO);
                    }


                    countPrice.set(CurrencyUtil.scaleMoney(countPrice.get().add(skuDiscountPrice), RoundingMode.HALF_UP));

                }
            });
        }
    }

    /**
     * 计算历史普通优惠分摊的四位占比；总额为0时保留旧入口返回0的兼容行为。
     * 单品立减组合使用独立的正预算分摊规则，不经过此入口；业务除法不要复用该兼容语义。
     *
     * @param amount 当前商品金额，单位元
     * @param total 参与商品金额合计，单位元
     * @return 四位小数占比，HALF_UP舍入；总额为0时为0
     */
    private static BigDecimal allocationRatio(BigDecimal amount, BigDecimal total) {
        return total.signum() == 0 ? BigDecimal.ZERO : CurrencyUtil.divDecimal(amount, total, 4, RoundingMode.HALF_UP);
    }

    /**
     * 检查活动有效时间
     *
     * @param startTime     活动开始时间
     * @param endTime       活动结束时间
     * @param promotionType 活动类型
     * @param promotionId   活动ID
     * @return 是否有效
     */
    private static boolean checkPromotionValidTime(Date startTime, Date endTime, String promotionType, String promotionId) {
        long now = System.currentTimeMillis();
        if (startTime.getTime() > now) {
            log.error("商品ID为{}的{}活动开始时间小于当时时间，活动未开始！", promotionId, promotionType);
            return false;
        }
        if (endTime.getTime() < now) {
            log.error("活动ID为{}的{}活动结束时间大于当时时间，活动已结束！", promotionId, promotionType);
            return false;
        }
        return true;
    }
}
