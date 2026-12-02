package cn.lili.modules.promotion.serviceimpl;

import cn.hutool.core.collection.CollUtil;
import cn.hutool.core.date.DateUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.cart.entity.vo.FullDiscountVO;
import cn.lili.modules.promotion.entity.dos.FullDiscount;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.search.BasePromotionsSearchParams;
import cn.lili.modules.promotion.entity.dto.search.PromotionGoodsSearchParams;
import cn.lili.modules.promotion.entity.enums.FullDiscountTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.mapper.FullDiscountMapper;
import cn.lili.modules.promotion.service.FullDiscountService;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.promotion.support.FullDiscountRuleSupport;
import cn.lili.modules.promotion.support.FullDiscountViewSupport;
import cn.lili.modules.promotion.support.PromotionLifecycleSupport;
import cn.lili.modules.promotion.tools.PromotionTools;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Set;

import static cn.lili.modules.promotion.tools.PromotionTools.queryPromotionStatus;

/**
 * 满优惠业务层实现（支持满减 FULL_MINUS、满折 FULL_RATE、满赠 FULL_GIFT、满件减钱 FULL_COUNT_MINUS、单品立减 SINGLE_REDUCTION 及 1~3 级阶梯）。
 * 多玩法规则校验与冗余字段归一化委托给 {@link FullDiscountRuleSupport}，详情视图元数据补齐委托给 {@link FullDiscountViewSupport}。
 * <p>
 * 关键业务规则：
 * <ul>
 * <li>同一店铺重叠时间段内：全品类（ALL）满额活动与任何满额活动互斥；指定商品（PORTION_GOODS）活动之间只要参与 SKU 无交集即可共存。</li>
 * <li>单品级（SINGLE_REDUCTION）与店铺级活动可叠加，但同 SKU 两个单品立减在重叠时间段内互斥。</li>
 * <li>已关闭或已结束的终态活动不可编辑或重新开启，只能复制新建。</li>
 * </ul>
 *
 * @author Chopper
 * @since 2020/8/21
 */
@Service
@RequiredArgsConstructor
public class FullDiscountServiceImpl implements FullDiscountService {

    /** 满优惠活动持久层 */
    private final FullDiscountMapper fullDiscountMapper;

    /** 促销生命周期支撑组件 */
    private final PromotionLifecycleSupport promotionLifecycle;

    /** 促销商品服务 */
    private final PromotionGoodsService promotionGoodsService;

    /** 满优惠多玩法规则校验支撑组件 */
    private final FullDiscountRuleSupport ruleSupport;

    /** 满优惠详情视图补齐支撑组件 */
    private final FullDiscountViewSupport viewSupport;

    @Override
    public FullDiscount getById(String id) {
        return promotionLifecycle.getById(fullDiscountMapper, id);
    }

    @Override
    public List<FullDiscount> list(Wrapper<FullDiscount> queryWrapper) {
        return promotionLifecycle.list(fullDiscountMapper, queryWrapper);
    }

    @Override
    public long count(Wrapper<FullDiscount> queryWrapper) {
        return promotionLifecycle.count(fullDiscountMapper, queryWrapper);
    }

    @Override
    public boolean updateById(FullDiscount entity) {
        return promotionLifecycle.updateById(fullDiscountMapper, entity);
    }

    @Override
    public <S extends BasePromotionsSearchParams> IPage<FullDiscount> pageFindAll(S searchParams, PageVO page) {
        return promotionLifecycle.pageFindAll(fullDiscountMapper, searchParams, page);
    }

    @Override
    public <S extends BasePromotionsSearchParams> List<FullDiscount> listFindAll(S searchParams) {
        return promotionLifecycle.listFindAll(fullDiscountMapper, searchParams);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean savePromotions(FullDiscount promotions) {
        return promotionLifecycle.savePromotions(fullDiscountMapper, this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removePromotions(List<String> ids) {
        return promotionLifecycle.removePromotions(fullDiscountMapper, this, ids);
    }

    @Override
    public void checkStatus(FullDiscount promotions) {
        promotionLifecycle.checkStatus(this, promotions);
    }

    @Override
    public List<FullDiscount> listByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return Collections.emptyList();
        }
        return fullDiscountMapper.selectBatchIds(ids);
    }

    @Override
    public List<FullDiscountVO> currentPromotion(List<String> storeId) {
        List<FullDiscountVO> result = new ArrayList<>();
        QueryWrapper<FullDiscount> queryWrapper = new QueryWrapper<>();
        queryWrapper.in(storeId != null && !storeId.isEmpty(), "store_id", storeId);
        queryWrapper.and(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.START));
        List<FullDiscount> list = this.list(queryWrapper);
        if (list != null) {
            for (FullDiscount fullDiscount : list) {
                PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
                searchParams.setPromotionId(fullDiscount.getId());
                FullDiscountVO fullDiscountVO = new FullDiscountVO(fullDiscount);
                fullDiscountVO.setPromotionGoodsList(promotionGoodsService.listFindAll(searchParams));
                viewSupport.enrichGiftItemMetadata(fullDiscountVO);
                result.add(fullDiscountVO);
            }
        }
        return result;
    }

    /**
     * 获取满优惠活动详情（含阶梯规则及赠品 SKU 最新元数据）。
     *
     * @param id 满优惠活动 ID
     * @return 满优惠活动详情 VO
     */
    @Override
    public FullDiscountVO getFullDiscount(String id) {
        FullDiscount fullDiscount = this.checkFullDiscountExist(id);
        FullDiscountVO fullDiscountVO = new FullDiscountVO(fullDiscount);
        PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
        searchParams.setPromotionId(fullDiscount.getId());
        fullDiscountVO.setPromotionGoodsList(promotionGoodsService.listFindAll(searchParams));
        viewSupport.enrichPromotionGoodsMetadata(fullDiscountVO);
        viewSupport.enrichGiftItemMetadata(fullDiscountVO);
        return fullDiscountVO;
    }

    /**
     * 允许在同店铺同时间段存在不同商品范围的满额活动，由 {@link #checkSameScopeConflict(FullDiscount)} 执行精细化冲突校验。
     *
     * @return true
     */
    @Override
    public boolean allowExistSame() {
        return true;
    }

    @Override
    public void checkPromotions(FullDiscount promotions) {
        promotionLifecycle.checkPromotions(this, promotions);
        if (promotions instanceof FullDiscountVO fullDiscountVO) {
            PromotionTools.checkPromotionTime(fullDiscountVO.getStartTime(), fullDiscountVO.getEndTime());
        }
        if (FullDiscountTypeEnum.FULL_COUNT_MINUS.name().equals(promotions.getActivityType())
                || FullDiscountTypeEnum.SINGLE_REDUCTION.name().equals(promotions.getActivityType())) {
            ruleSupport.checkDiscountScope(promotions);
        }
        // 校验同店铺同时间段的全品类或指定 SKU 重叠冲突
        this.checkSameScopeConflict(promotions);
        // 检查单品立减或满额/满件阶梯规则，并同步冗余字段
        ruleSupport.validateAndNormalizeRules(promotions);
    }

    @Override
    @Transactional(rollbackFor = {Exception.class})
    public boolean updatePromotions(FullDiscount promotions) {
        if (promotions != null && CharSequenceUtil.isNotBlank(promotions.getId())) {
            FullDiscount existing = this.checkFullDiscountExist(promotions.getId());
            ensureMutableActivity(existing, "编辑");
        }
        return promotionLifecycle.updatePromotions(fullDiscountMapper, this, promotions);
    }

    @Override
    @Transactional(rollbackFor = {Exception.class})
    public boolean updateStatus(List<String> ids, Long startTime, Long endTime) {
        if (startTime != null && endTime != null && CollUtil.isNotEmpty(ids)) {
            for (FullDiscount existing : this.listByIds(ids)) {
                ensureMutableActivity(existing, "重新开启");
            }
        }
        return promotionLifecycle.updateStatus(fullDiscountMapper, this, ids, startTime, endTime);
    }

    @Override
    @Transactional(rollbackFor = {Exception.class})
    public boolean updatePromotionsGoods(FullDiscount promotions) {
        // 单品立减使用独立的促销映射键，生命周期及存储仍复用当前活动表；关闭时沿用统一删除绑定。
        boolean single = FullDiscountTypeEnum.SINGLE_REDUCTION.name().equals(promotions.getActivityType());
        boolean result = (single && promotions.getStartTime() != null && promotions.getEndTime() != null)
                || promotionLifecycle.updatePromotionsGoods(this, promotions);
        if (!PromotionsStatusEnum.CLOSE.name().equals(promotions.getPromotionStatus())
                && PromotionsScopeTypeEnum.PORTION_GOODS.name().equals(promotions.getScopeType())
                && promotions instanceof FullDiscountVO fullDiscountVO) {
            List<PromotionGoods> promotionGoodsList =
                    PromotionTools.promotionGoodsInit(fullDiscountVO.getPromotionGoodsList(), fullDiscountVO,
                            single ? PromotionTypeEnum.SINGLE_REDUCTION : PromotionTypeEnum.FULL_DISCOUNT);
            this.promotionGoodsService.deletePromotionGoods(Collections.singletonList(promotions.getId()));
            // 促销活动商品更新
            result = this.promotionGoodsService.saveBatch(promotionGoodsList);
        }
        return result;
    }

    @Override
    public PromotionTypeEnum getPromotionType() {
        return PromotionTypeEnum.FULL_DISCOUNT;
    }

    /**
     * 校验同一店铺在重叠时间段内的活动范围与 SKU 冲突：
     * <ul>
     * <li>若新活动为全品类（ALL），则重叠时间段内同店铺不能有任何满额类活动（全品类或指定商品）；</li>
     * <li>若新活动为指定商品（PORTION_GOODS），则重叠时间段内同店铺不能有全品类活动，且不能与其他指定商品活动的 SKU 产生交集。</li>
     * </ul>
     *
     * @param promotions 待保存或更新的满额活动
     */
    protected void checkSameScopeConflict(FullDiscount promotions) {
        if (promotions.getStartTime() == null || promotions.getEndTime() == null
                || CharSequenceUtil.isBlank(promotions.getStoreId())) {
            return;
        }
        QueryWrapper<FullDiscount> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("store_id", promotions.getStoreId());
        queryWrapper.eq("delete_flag", false);
        if (CharSequenceUtil.isNotBlank(promotions.getId())) {
            queryWrapper.ne("id", promotions.getId());
        }
        queryWrapper.and(i -> i.or(queryPromotionStatus(PromotionsStatusEnum.NEW))
                .or(queryPromotionStatus(PromotionsStatusEnum.START)));
        queryWrapper.and(i -> i.or(j -> j.between("start_time",
                        DateUtil.beginOfDay(promotions.getStartTime()),
                        DateUtil.endOfDay(promotions.getEndTime()))
                .or().between("end_time",
                        DateUtil.beginOfDay(promotions.getStartTime()),
                        DateUtil.endOfDay(promotions.getEndTime()))
                .or(k -> k.le("start_time", promotions.getStartTime()).ge("end_time", promotions.getEndTime()))));

        List<FullDiscount> candidateList = this.list(queryWrapper);
        if (CollUtil.isEmpty(candidateList)) {
            return;
        }

        Set<String> currentSkuIds = ruleSupport.extractScopeSkuIds(promotions);
        boolean currentIsAll = PromotionsScopeTypeEnum.ALL.name().equals(promotions.getScopeType());

        for (FullDiscount existing : candidateList) {
            // 单品级与店铺级可以叠加；两个单品立减仍需按 SKU 和活动时间互斥。
            boolean single = FullDiscountTypeEnum.SINGLE_REDUCTION.name().equals(promotions.getActivityType());
            boolean existingSingle = FullDiscountTypeEnum.SINGLE_REDUCTION.name().equals(existing.getActivityType());
            if (single != existingSingle) {
                continue;
            }
            if (existing.getStartTime() == null || existing.getEndTime() == null) {
                continue;
            }
            if (!PromotionLifecycleSupport.isOverlapping(promotions.getStartTime(), promotions.getEndTime(),
                    existing.getStartTime(), existing.getEndTime())) {
                continue;
            }
            boolean existingIsAll = PromotionsScopeTypeEnum.ALL.name().equals(existing.getScopeType());
            // 任一方为全店活动，则必定冲突
            if (currentIsAll || existingIsAll) {
                throw new ServiceException(ResultCode.PROMOTION_SAME_ACTIVE_EXIST);
            }
            // 双方均为指定商品，检查 SKU 集合是否有交集
            Set<String> existingSkuIds = ruleSupport.extractScopeSkuIds(existing);
            if (!Collections.disjoint(currentSkuIds, existingSkuIds)) {
                throw new ServiceException(ResultCode.PROMOTION_SKU_CONFLICT);
            }
        }
    }

    /**
     * 校验活动是否处于不可变更的终态（已关闭或已结束），终态活动只能通过复制新建。
     *
     * @param activity 数据库中的原活动记录
     * @param action   当前操作名称（如“编辑”或“重新开启”）
     */
    private void ensureMutableActivity(FullDiscount activity, String action) {
        if (activity == null) {
            return;
        }
        String status = activity.getPromotionStatus();
        if (PromotionsStatusEnum.CLOSE.name().equals(status) || PromotionsStatusEnum.END.name().equals(status)) {
            throw new ServiceException("已关闭或已结束的活动不可" + action + "，请复制创建新活动");
        }
    }

    /**
     * 检查满优惠活动是否存在。
     *
     * @param id 满优惠活动 ID
     * @return 满优惠活动
     */
    private FullDiscount checkFullDiscountExist(String id) {
        FullDiscount fullDiscount = this.getById(id);
        if (fullDiscount == null) {
            throw new ServiceException(ResultCode.FULL_DISCOUNT_NOT_EXIST_ERROR);
        }
        return fullDiscount;
    }
}
