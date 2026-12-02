package cn.lili.modules.promotion.support;

import cn.hutool.core.collection.CollUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.support.GoodsSkuReadSupport;
import cn.lili.modules.order.cart.entity.vo.FullDiscountVO;
import cn.lili.modules.promotion.entity.dos.FullDiscount;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.FullDiscountGiftItem;
import cn.lili.modules.promotion.entity.dto.FullDiscountRuleDTO;
import cn.lili.modules.promotion.entity.enums.FullDiscountTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.service.PromotionConflictService;
import com.alibaba.fastjson2.JSON;
import lombok.RequiredArgsConstructor;
import org.springframework.beans.BeanUtils;
import org.springframework.stereotype.Component;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * 满优惠多玩法规则校验与归一化支撑组件，负责满减、满折、满赠、满件减钱及单品立减的范围校验、阶梯校验、冗余字段同步与标题生成。
 * <p>
 * 关键业务规则：
 * <ul>
 * <li>满件减钱与单品立减必须校验店铺归属并以服务端 SKU 快照重建关联商品，拒绝跨店商品与空范围；单品立减额外校验同 SKU 排他冲突。</li>
 * <li>阶梯活动支持 1~3 级阶梯：满件减钱按整数件数严格递增且减免金额最多两位小数；金额门槛活动按门槛严格递增，满减金额须严格递增且小于对应门槛，满折折扣须严格递减，满赠每阶梯 1~3 个不重复 SKU 且单品 1~10 件。</li>
 * <li>单品立减仅允许 1 条无门槛每件立减规则，减免金额须小于全部参与 SKU 当前售价，且禁止夹带赠品、赠券、积分或免邮权益。</li>
 * </ul>
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Component
@RequiredArgsConstructor
public class FullDiscountRuleSupport {

    /** 最大阶梯数（最多 3 级阶梯） */
    private static final int MAX_TIER_SIZE = 3;

    /** 每级阶梯最多可选赠品 SKU 数量（3 个） */
    private static final int MAX_GIFT_PER_TIER = 3;

    /** 单个赠品最大赠送件数（10 件） */
    private static final int MAX_GIFT_ITEM_NUM = 10;

    /** 门槛与减免金额上限（元） */
    private static final double MAX_THRESHOLD_MONEY = 99999999.00D;

    /** 满件减钱件数门槛上限（件） */
    private static final double MAX_COUNT_THRESHOLD = 999999D;

    /** 折扣上限（10 折） */
    private static final int MAX_DISCOUNT_RATE = 10;

    /** 优惠券满额引用校验支撑组件 */
    private final CouponPromotionReferenceSupport couponReferences;

    /** 商品规格只读支撑组件 */
    private final GoodsSkuReadSupport skuReads;

    /** 促销冲突校验服务 */
    private final PromotionConflictService promotionConflictService;

    /**
     * 校验多件优惠及单品立减的适用范围与商品归属，以服务端 SKU 信息重建关联，拒绝跨店商品和空范围。
     *
     * @param promotions 满件或单品立减参数；全店不保留客户端范围，指定商品必须全部属于当前店铺
     */
    public void checkDiscountScope(FullDiscount promotions) {
        if (CharSequenceUtil.isBlank(promotions.getStoreId())) {
            throw new ServiceException("活动必须关联店铺");
        }
        boolean single = FullDiscountTypeEnum.SINGLE_REDUCTION.name().equals(promotions.getActivityType());
        if (single && CharSequenceUtil.isBlank(promotions.getPromotionName())) {
            throw new ServiceException("单品立减活动名称不能为空");
        }
        if (single && !PromotionsScopeTypeEnum.PORTION_GOODS.name().equals(promotions.getScopeType())) {
            throw new ServiceException("单品立减必须选择指定SKU");
        }
        if (PromotionsScopeTypeEnum.ALL.name().equals(promotions.getScopeType())) {
            promotions.setScopeId(null);
            return;
        }
        if (!PromotionsScopeTypeEnum.PORTION_GOODS.name().equals(promotions.getScopeType())) {
            throw new ServiceException("活动仅支持全店或指定SKU");
        }
        Set<String> ids = extractScopeSkuIds(promotions);
        if (ids.isEmpty()) {
            throw new ServiceException("请选择参加活动的商品");
        }
        List<PromotionGoods> goods = new ArrayList<>();
        for (String id : ids) {
            GoodsSku sku = skuReads.getGoodsSkuByIdFromCache(id);
            if (sku == null || !Objects.equals(sku.getStoreId(), promotions.getStoreId())) {
                throw new ServiceException("活动商品不存在或不属于当前店铺");
            }
            if (single) {
                promotionConflictService.checkSkuExclusiveConflict(PromotionTypeEnum.SINGLE_REDUCTION, id,
                        promotions.getStartTime(), promotions.getEndTime(), promotions.getId(), sku.getGoodsName());
            }
            PromotionGoods item = new PromotionGoods();
            BeanUtils.copyProperties(sku, item);
            item.setId(null);
            item.setSkuId(id);
            goods.add(item);
        }
        promotions.setScopeId(String.join(",", ids));
        if (promotions instanceof FullDiscountVO vo) {
            vo.setPromotionGoodsList(goods);
        }
    }

    /**
     * 校验满减、满折、满赠、满件减钱及单品立减规则（兼容阶梯列表与旧版单门槛入参），并同步冗余字段、JSON 与汇总标题。
     *
     * @param fullDiscount 满优惠活动参数信息
     */
    public void validateAndNormalizeRules(FullDiscount fullDiscount) {
        List<FullDiscountRuleDTO> ruleList = extractRuleList(fullDiscount);
        String activityType = resolveActivityType(fullDiscount, ruleList);
        if (!FullDiscountTypeEnum.isValid(activityType)) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_WAY_ERROR);
        }
        fullDiscount.setActivityType(activityType);
        if (FullDiscountTypeEnum.SINGLE_REDUCTION.name().equals(activityType)) {
            validateSingleReduction(fullDiscount, ruleList);
            return;
        }

        if (CollUtil.isEmpty(ruleList) || ruleList.size() > MAX_TIER_SIZE) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_TIER_SIZE_ERROR);
        }

        boolean countMinus = FullDiscountTypeEnum.FULL_COUNT_MINUS.name().equals(activityType);
        validateTieredRules(activityType, ruleList, countMinus);
        normalizeExtraBenefits(fullDiscount, countMinus);
        syncFirstTierFields(fullDiscount, activityType, ruleList, countMinus);

        fullDiscount.setRulesJson(JSON.toJSONString(ruleList));
        if (fullDiscount instanceof FullDiscountVO vo) {
            vo.setRuleList(ruleList);
        }
        fullDiscount.setTitle(buildSummaryTitle(activityType, ruleList));
    }

    /**
     * 提取满额活动关联的指定商品 SKU ID 集合。
     *
     * @param promotions 满额活动实体或 VO
     * @return SKU ID 集合
     */
    public Set<String> extractScopeSkuIds(FullDiscount promotions) {
        Set<String> skuIds = new HashSet<>();
        if (CharSequenceUtil.isNotBlank(promotions.getScopeId())) {
            Arrays.stream(promotions.getScopeId().split(","))
                    .map(String::trim)
                    .filter(CharSequenceUtil::isNotBlank)
                    .forEach(skuIds::add);
        }
        if (promotions instanceof FullDiscountVO vo && CollUtil.isNotEmpty(vo.getPromotionGoodsList())) {
            vo.getPromotionGoodsList().stream()
                    .filter(Objects::nonNull)
                    .map(PromotionGoods::getSkuId)
                    .filter(CharSequenceUtil::isNotBlank)
                    .forEach(skuIds::add);
        }
        return skuIds;
    }

    /**
     * 校验 1~3 级阶梯活动的门槛与优惠单调性，并清理非当前玩法的无关字段。
     *
     * @param activityType 活动子类型
     * @param ruleList     阶梯规则列表
     * @param countMinus   是否为满件减钱玩法
     */
    private void validateTieredRules(String activityType, List<FullDiscountRuleDTO> ruleList, boolean countMinus) {
        double prevCount = 0D;
        BigDecimal prevMoney = BigDecimal.ZERO;
        BigDecimal prevMinus = BigDecimal.ZERO;
        double prevRate = MAX_DISCOUNT_RATE;

        for (int i = 0; i < ruleList.size(); i++) {
            FullDiscountRuleDTO rule = ruleList.get(i);
            if (rule == null) {
                throw new ServiceException(ResultCode.FULL_DISCOUNT_TIER_THRESHOLD_ERROR);
            }
            if (countMinus) {
                prevCount = validateCountMinusThreshold(rule, i, prevCount);
            } else {
                prevMoney = validateMoneyThreshold(rule, i, prevMoney);
            }

            if (FullDiscountTypeEnum.FULL_MINUS.name().equals(activityType) || countMinus) {
                prevMinus = validateMinusTier(rule, i, prevMinus, countMinus);
            } else if (FullDiscountTypeEnum.FULL_RATE.name().equals(activityType)) {
                prevRate = validateRateTier(rule, i, prevRate);
            } else if (FullDiscountTypeEnum.FULL_GIFT.name().equals(activityType)) {
                validateTierGiftItems(rule);
                rule.setFullMinus(null);
                rule.setFullRate(null);
            }
        }
    }

    /**
     * 校验满件减钱的件数门槛须为 2~999999 的整数且严格递增。
     *
     * @param rule      当前阶梯规则
     * @param index     阶梯索引
     * @param prevCount 上一级件数门槛
     * @return 当前级件数门槛
     */
    private double validateCountMinusThreshold(FullDiscountRuleDTO rule, int index, double prevCount) {
        Double threshold = rule.getFullNum();
        if (threshold == null || !Double.isFinite(threshold)
                || threshold < 2 || threshold > MAX_COUNT_THRESHOLD || threshold != Math.rint(threshold)) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_TIER_THRESHOLD_ERROR, "各阶梯件数须为2~999999的整数且严格递增");
        }
        if (index > 0 && threshold <= prevCount) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_TIER_THRESHOLD_ERROR, "各阶梯件数须为2~999999的整数且严格递增");
        }
        rule.setFullMoney(null);
        return threshold;
    }

    /**
     * 校验金额门槛须在 (0, MAX_THRESHOLD_MONEY] 内且严格递增。
     *
     * @param rule      当前阶梯规则
     * @param index     阶梯索引
     * @param prevMoney 上一级金额门槛
     * @return 当前级金额门槛
     */
    private BigDecimal validateMoneyThreshold(FullDiscountRuleDTO rule, int index, BigDecimal prevMoney) {
        BigDecimal threshold = rule.getFullMoney();
        if (threshold == null || threshold.compareTo(BigDecimal.ZERO) <= 0
                || threshold.compareTo(BigDecimal.valueOf(MAX_THRESHOLD_MONEY)) > 0) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_TIER_THRESHOLD_ERROR);
        }
        if (index > 0 && threshold.compareTo(prevMoney) <= 0) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_TIER_THRESHOLD_ERROR);
        }
        rule.setFullNum(null);
        return threshold;
    }

    /**
     * 校验满减或满件减钱的减免金额及阶梯递增约束。
     *
     * @param rule       当前阶梯规则
     * @param index      阶梯索引
     * @param prevMinus  上一级减免金额
     * @param countMinus 是否为满件减钱玩法
     * @return 当前级减免金额
     */
    private BigDecimal validateMinusTier(FullDiscountRuleDTO rule, int index, BigDecimal prevMinus, boolean countMinus) {
        if (countMinus) {
            BigDecimal minus = rule.getFullMinus();
            if (minus == null || minus.compareTo(BigDecimal.ZERO) <= 0
                    || minus.compareTo(BigDecimal.valueOf(MAX_THRESHOLD_MONEY)) > 0
                    || minus.stripTrailingZeros().scale() > 2) {
                throw new ServiceException("满件优惠金额须为0.01~99999999元，最多保留两位小数");
            }
        } else {
            validateFullMinus(rule.getFullMinus(), rule.getFullMoney());
        }
        if (index > 0 && rule.getFullMinus().compareTo(prevMinus) <= 0) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_TIER_MINUS_ERROR);
        }
        rule.setFullRate(null);
        rule.setGiftItems(null);
        return rule.getFullMinus();
    }

    /**
     * 校验满折折扣数值及阶梯严格递减约束（折扣力度递增）。
     *
     * @param rule     当前阶梯规则
     * @param index    阶梯索引
     * @param prevRate 上一级折扣数值
     * @return 当前级折扣数值
     */
    private double validateRateTier(FullDiscountRuleDTO rule, int index, double prevRate) {
        validateFullRate(rule.getFullRate());
        if (index > 0 && rule.getFullRate() >= prevRate) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_TIER_RATE_ERROR);
        }
        rule.setFullMinus(null);
        rule.setGiftItems(null);
        return rule.getFullRate();
    }

    /**
     * 归一化附属权益配置：多件优惠禁止夹带赠券、积分与免邮；其余玩法按开关校验赠券引用。
     *
     * @param fullDiscount 满优惠活动
     * @param countMinus   是否为满件减钱玩法
     */
    private void normalizeExtraBenefits(FullDiscount fullDiscount, boolean countMinus) {
        // 多件优惠仅发放现金减免，清理客户端传入的附属权益，避免绕过独立入口扩大让利。
        if (countMinus) {
            fullDiscount.setCouponFlag(false);
            fullDiscount.setPointFlag(false);
            fullDiscount.setPoint(null);
            fullDiscount.setFreeFreightFlag(false);
        }
        // 若历史单门槛入参带有优惠券，仍保持兼容校验
        if (Boolean.TRUE.equals(fullDiscount.getCouponFlag())) {
            couponReferences.checkCouponExists(fullDiscount.getCouponId());
        } else {
            fullDiscount.setCouponFlag(false);
            fullDiscount.setCouponId(null);
        }
    }

    /**
     * 将第 1 级阶梯同步至主表冗余字段，保持搜索、列表及旧版调用方兼容。
     *
     * @param fullDiscount 满优惠活动
     * @param activityType 活动子类型
     * @param ruleList     阶梯规则列表
     * @param countMinus   是否为满件减钱玩法
     */
    private void syncFirstTierFields(FullDiscount fullDiscount, String activityType,
                                     List<FullDiscountRuleDTO> ruleList, boolean countMinus) {
        FullDiscountRuleDTO firstRule = ruleList.get(0);
        fullDiscount.setFullMoney(countMinus ? BigDecimal.ZERO : firstRule.getFullMoney());
        if (FullDiscountTypeEnum.FULL_MINUS.name().equals(activityType) || countMinus) {
            fullDiscount.setFullMinusFlag(true);
            fullDiscount.setFullMinus(firstRule.getFullMinus());
            fullDiscount.setFullRateFlag(false);
            fullDiscount.setFullRate(null);
            fullDiscount.setGiftFlag(false);
            fullDiscount.setGiftId(null);
        } else if (FullDiscountTypeEnum.FULL_RATE.name().equals(activityType)) {
            fullDiscount.setFullMinusFlag(false);
            fullDiscount.setFullMinus(null);
            fullDiscount.setFullRateFlag(true);
            fullDiscount.setFullRate(firstRule.getFullRate());
            fullDiscount.setGiftFlag(false);
            fullDiscount.setGiftId(null);
        } else if (FullDiscountTypeEnum.FULL_GIFT.name().equals(activityType)) {
            fullDiscount.setFullMinusFlag(false);
            fullDiscount.setFullMinus(null);
            fullDiscount.setFullRateFlag(false);
            fullDiscount.setFullRate(null);
            fullDiscount.setGiftFlag(true);
            String firstTierGiftIds = firstRule.getGiftItems().stream()
                    .map(FullDiscountGiftItem::getSkuId)
                    .filter(CharSequenceUtil::isNotBlank)
                    .collect(Collectors.joining(","));
            fullDiscount.setGiftId(firstTierGiftIds);
        }
    }

    /**
     * 校验单品立减的唯一规则，每件减免按元保留两位小数，必须小于每个参与 SKU 的当前售价。
     * 仅保存减额而不锁死商品价格；结算按实时售价重算。附属赠品、赠券、积分与免邮均不可夹带。
     *
     * @param activity 单品立减活动
     * @param rules    唯一无门槛规则，使用 fullMinus 作为每件减额
     */
    private void validateSingleReduction(FullDiscount activity, List<FullDiscountRuleDTO> rules) {
        if (rules == null || rules.size() != 1 || rules.get(0) == null) {
            throw new ServiceException("单品立减仅允许一条每件减额规则");
        }
        FullDiscountRuleDTO rule = rules.get(0);
        BigDecimal amount = rule.getFullMinus();
        if (amount == null || amount.compareTo(BigDecimal.ZERO) <= 0
                || amount.compareTo(BigDecimal.valueOf(MAX_THRESHOLD_MONEY)) > 0
                || amount.stripTrailingZeros().scale() > 2) {
            throw new ServiceException("每件立减金额须为0.01~99999999元，最多保留两位小数");
        }
        for (String skuId : extractScopeSkuIds(activity)) {
            GoodsSku sku = skuReads.getGoodsSkuByIdFromCache(skuId);
            if (sku == null || sku.getPrice() == null || amount.compareTo(sku.getPrice()) >= 0) {
                throw new ServiceException("每件立减金额必须小于所有参与SKU的售价");
            }
        }
        rule.setFullMoney(null);
        rule.setFullNum(null);
        rule.setFullRate(null);
        rule.setGiftItems(null);
        activity.setFullMoney(BigDecimal.ZERO);
        activity.setFullMinusFlag(true);
        activity.setFullMinus(amount);
        activity.setFullRateFlag(false);
        activity.setFullRate(null);
        activity.setGiftFlag(false);
        activity.setGiftId(null);
        activity.setCouponFlag(false);
        activity.setCouponId(null);
        activity.setPointFlag(false);
        activity.setPoint(null);
        activity.setFreeFreightFlag(false);
        activity.setRulesJson(JSON.toJSONString(rules));
        activity.setTitle("每件立减" + amount.stripTrailingZeros().toPlainString() + "元");
        if (activity instanceof FullDiscountVO vo) {
            vo.setRuleList(rules);
        }
    }

    /**
     * 从入参提取阶梯规则列表（支持 VO.ruleList、rulesJson 及旧版单门槛字段自动转换）。
     *
     * @param fullDiscount 满额活动实体或 VO
     * @return 阶梯规则列表
     */
    private List<FullDiscountRuleDTO> extractRuleList(FullDiscount fullDiscount) {
        if (fullDiscount instanceof FullDiscountVO vo && CollUtil.isNotEmpty(vo.getRuleList())) {
            return vo.getRuleList();
        }
        if (CharSequenceUtil.isNotBlank(fullDiscount.getRulesJson())) {
            try {
                List<FullDiscountRuleDTO> parsed = JSON.parseArray(fullDiscount.getRulesJson(), FullDiscountRuleDTO.class);
                if (CollUtil.isNotEmpty(parsed)) {
                    return parsed;
                }
            } catch (Exception ignored) {
                // 解析失败走下方单门槛兜底
            }
        }
        // 件数门槛只接受阶梯规则，不能回退到历史金额字段。
        if (!FullDiscountTypeEnum.FULL_COUNT_MINUS.name().equals(fullDiscount.getActivityType())
                && fullDiscount.getFullMoney() != null) {
            FullDiscountRuleDTO singleRule = new FullDiscountRuleDTO();
            singleRule.setFullMoney(fullDiscount.getFullMoney());
            singleRule.setFullMinus(fullDiscount.getFullMinus());
            singleRule.setFullRate(fullDiscount.getFullRate());
            if (Boolean.TRUE.equals(fullDiscount.getGiftFlag()) && CharSequenceUtil.isNotBlank(fullDiscount.getGiftId())) {
                List<FullDiscountGiftItem> giftItems = Arrays.stream(fullDiscount.getGiftId().split(","))
                        .map(String::trim)
                        .filter(CharSequenceUtil::isNotBlank)
                        .map(skuId -> FullDiscountGiftItem.builder().skuId(skuId).num(1).build())
                        .collect(Collectors.toList());
                singleRule.setGiftItems(giftItems);
            }
            return new ArrayList<>(Collections.singletonList(singleRule));
        }
        return Collections.emptyList();
    }

    /**
     * 解析活动子类型（优先取显式传入的 activityType，未传时根据标志位或阶梯字段推断）。
     *
     * @param fullDiscount 满额活动
     * @param ruleList     阶梯列表
     * @return 活动子类型编码
     */
    private String resolveActivityType(FullDiscount fullDiscount, List<FullDiscountRuleDTO> ruleList) {
        if (CharSequenceUtil.isNotBlank(fullDiscount.getActivityType())) {
            return fullDiscount.getActivityType();
        }
        if (Boolean.TRUE.equals(fullDiscount.getFullMinusFlag())) {
            return FullDiscountTypeEnum.FULL_MINUS.name();
        }
        if (Boolean.TRUE.equals(fullDiscount.getFullRateFlag())) {
            return FullDiscountTypeEnum.FULL_RATE.name();
        }
        if (Boolean.TRUE.equals(fullDiscount.getGiftFlag())) {
            return FullDiscountTypeEnum.FULL_GIFT.name();
        }
        if (CollUtil.isNotEmpty(ruleList)) {
            FullDiscountRuleDTO first = ruleList.get(0);
            if (first != null) {
                if (first.getFullMinus() != null && first.getFullMinus().signum() > 0) {
                    return FullDiscountTypeEnum.FULL_MINUS.name();
                }
                if (first.getFullRate() != null && first.getFullRate() > 0) {
                    return FullDiscountTypeEnum.FULL_RATE.name();
                }
                if (CollUtil.isNotEmpty(first.getGiftItems())) {
                    return FullDiscountTypeEnum.FULL_GIFT.name();
                }
            }
        }
        return null;
    }

    /**
     * 校验满赠单级阶梯的赠品列表（1~3 个不重复赠品 SKU，每个赠品 1~10 件，并回填商品信息快照）。
     *
     * @param rule 单级阶梯规则
     */
    private void validateTierGiftItems(FullDiscountRuleDTO rule) {
        List<FullDiscountGiftItem> giftItems = rule.getGiftItems();
        if (CollUtil.isEmpty(giftItems)) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_GIFT_ERROR);
        }
        if (giftItems.size() > MAX_GIFT_PER_TIER) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_GIFT_SIZE_ERROR);
        }
        Set<String> seenSkuIds = new HashSet<>();
        for (FullDiscountGiftItem item : giftItems) {
            if (item == null || CharSequenceUtil.isBlank(item.getSkuId())) {
                throw new ServiceException(ResultCode.FULL_DISCOUNT_GIFT_ERROR);
            }
            if (!seenSkuIds.add(item.getSkuId())) {
                throw new ServiceException(ResultCode.FULL_DISCOUNT_GIFT_SIZE_ERROR);
            }
            int num = item.getNum() == null ? 1 : item.getNum();
            if (num < 1 || num > MAX_GIFT_ITEM_NUM) {
                throw new ServiceException(ResultCode.FULL_DISCOUNT_GIFT_NUM_ERROR);
            }
            item.setNum(num);
            GoodsSku giftSku = checkGiftSku(item.getSkuId());
            item.setGoodsId(giftSku.getGoodsId());
            item.setGoodsName(giftSku.getGoodsName());
            item.setThumbnail(giftSku.getThumbnail());
            item.setSimpleSpecs(giftSku.getSimpleSpecs());
            item.setGoodsType(giftSku.getGoodsType());
            item.setPrice(giftSku.getPrice());
        }
    }

    /**
     * 检查赠品 SKU（E_COUPON 可作为满赠赠品，支付后由卡池自动发卡）。
     *
     * @param giftSkuId 赠品 SKU 编号
     * @return 赠品 SKU 实体
     */
    private GoodsSku checkGiftSku(String giftSkuId) {
        GoodsSku giftSku = skuReads.getGoodsSkuByIdFromCache(giftSkuId);
        if (giftSku == null) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_GIFT_ERROR);
        }
        return giftSku;
    }

    /**
     * 检查满减金额必须大于 0 且严格小于门槛金额。
     *
     * @param fullMinus 满减金额
     * @param fullMoney 优惠门槛
     */
    private void validateFullMinus(BigDecimal fullMinus, BigDecimal fullMoney) {
        if (fullMinus == null || fullMinus.compareTo(BigDecimal.ZERO) <= 0) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_MONEY_ERROR);
        }
        if (fullMinus.compareTo(fullMoney) >= 0) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_MONEY_GREATER_THAN_MINUS);
        }
    }

    /**
     * 检查打折数值须在 (0, 10) 区间内。
     *
     * @param fullRate 打折数值
     */
    private void validateFullRate(Double fullRate) {
        if (fullRate == null || fullRate <= 0 || fullRate >= MAX_DISCOUNT_RATE) {
            throw new ServiceException(ResultCode.FULL_RATE_NUM_ERROR);
        }
    }

    /**
     * 构建活动阶梯汇总标题。
     *
     * @param activityType 活动子类型
     * @param ruleList     阶梯规则列表
     * @return 汇总标题字符串
     */
    private String buildSummaryTitle(String activityType, List<FullDiscountRuleDTO> ruleList) {
        List<String> parts = new ArrayList<>();
        for (FullDiscountRuleDTO rule : ruleList) {
            if (FullDiscountTypeEnum.FULL_COUNT_MINUS.name().equals(activityType)) {
                parts.add("满" + rule.getFullNum().longValue() + "件减" + formatNumber(rule.getFullMinus()) + "元");
            } else if (FullDiscountTypeEnum.FULL_MINUS.name().equals(activityType)) {
                parts.add("满" + formatNumber(rule.getFullMoney()) + " 减" + formatNumber(rule.getFullMinus()));
            } else if (FullDiscountTypeEnum.FULL_RATE.name().equals(activityType)) {
                parts.add("满" + formatNumber(rule.getFullMoney()) + " 打" + formatNumber(rule.getFullRate()) + "折");
            } else if (FullDiscountTypeEnum.FULL_GIFT.name().equals(activityType)) {
                String giftNames = CollUtil.isEmpty(rule.getGiftItems()) ? "赠礼" :
                        rule.getGiftItems().stream()
                                .map(g -> (CharSequenceUtil.isNotBlank(g.getGoodsName()) ? g.getGoodsName() : "赠品")
                                        + "×" + g.validNum())
                                .collect(Collectors.joining("、"));
                parts.add("满" + formatNumber(rule.getFullMoney()) + " 赠" + giftNames);
            }
        }
        return String.join("；", parts);
    }

    /**
     * 格式化双精度数值文本，去除末尾无意义的零（如 10.0 -> 10）。
     *
     * @param val 待格式化的数值
     * @return 紧凑数值字符串
     */
    private String formatNumber(Double val) {
        if (val == null) {
            return "0";
        }
        return BigDecimal.valueOf(val).stripTrailingZeros().toPlainString();
    }

    /**
     * 格式化十进制金额，去除末尾无意义的零。
     *
     * @param val 待格式化的金额
     * @return 紧凑数值字符串
     */
    private String formatNumber(BigDecimal val) {
        if (val == null) {
            return "0";
        }
        return val.stripTrailingZeros().toPlainString();
    }
}
