package cn.lili.modules.promotion.serviceimpl;

import cn.hutool.json.JSONUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.promotion.entity.dos.CouponActivity;
import cn.lili.modules.promotion.entity.dos.CouponActivityItem;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.dto.CouponActivityDTO;
import cn.lili.modules.promotion.entity.dto.CouponActivityTrigger;
import cn.lili.modules.promotion.entity.dto.search.BasePromotionsSearchParams;
import cn.lili.modules.promotion.entity.enums.CouponActivitySendTypeEnum;
import cn.lili.modules.promotion.entity.enums.CouponActivityTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.entity.vos.CouponActivityItemVO;
import cn.lili.modules.promotion.entity.vos.CouponActivityVO;
import cn.lili.modules.promotion.entity.vos.CouponPackageQrCodeVO;
import cn.lili.modules.promotion.entity.vos.CouponPackageVO;
import cn.lili.modules.promotion.mapper.CouponActivityMapper;
import cn.lili.modules.promotion.service.CouponActivityItemService;
import cn.lili.modules.promotion.service.CouponActivityService;
import cn.lili.modules.promotion.service.MemberCouponSignService;
import cn.lili.modules.promotion.support.CouponActivityIssueSupport;
import cn.lili.modules.promotion.support.CouponPackageSupport;
import cn.lili.modules.promotion.support.PromotionLifecycleSupport;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.stream.Collectors;

/**
 * 优惠券活动业务层实现。
 * 精准发券执行与券包领取/二维码生成分别委托 {@link CouponActivityIssueSupport} 与 {@link CouponPackageSupport}。
 *
 * @author Bulbasaur
 * @since 2021/5/20 6:10 下午
 */
@Service
@Slf4j
@RequiredArgsConstructor
public class CouponActivityServiceImpl implements CouponActivityService {

    /** 优惠券活动持久层 */
    private final CouponActivityMapper couponActivityMapper;

    /** 促销生命周期支撑组件 */
    private final PromotionLifecycleSupport promotionLifecycle;

    /** 优惠券活动关联项服务 */
    private final CouponActivityItemService couponActivityItemService;

    /** 会员优惠券领取标记服务 */
    private final MemberCouponSignService memberCouponSignService;

    /** 缓存服务 */
    private final Cache<List<CouponActivityVO>> cache;

    /** 优惠券活动发券支撑组件 */
    private final CouponActivityIssueSupport issueSupport;

    /** 优惠券礼包支撑组件 */
    private final CouponPackageSupport packageSupport;

    @Override
    public CouponActivity getById(String id) {
        return promotionLifecycle.getById(couponActivityMapper, id);
    }

    @Override
    public List<CouponActivity> list(Wrapper<CouponActivity> queryWrapper) {
        return promotionLifecycle.list(couponActivityMapper, queryWrapper);
    }

    @Override
    public long count(Wrapper<CouponActivity> queryWrapper) {
        return promotionLifecycle.count(couponActivityMapper, queryWrapper);
    }

    @Override
    public boolean updateById(CouponActivity entity) {
        return promotionLifecycle.updateById(couponActivityMapper, entity);
    }

    @Override
    public <S extends BasePromotionsSearchParams> IPage<CouponActivity> pageFindAll(S searchParams, PageVO page) {
        return promotionLifecycle.pageFindAll(couponActivityMapper, searchParams, page);
    }

    @Override
    public <S extends BasePromotionsSearchParams> List<CouponActivity> listFindAll(S searchParams) {
        return promotionLifecycle.listFindAll(couponActivityMapper, searchParams);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean savePromotions(CouponActivity promotions) {
        return promotionLifecycle.savePromotions(couponActivityMapper, this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updatePromotions(CouponActivity promotions) {
        return promotionLifecycle.updatePromotions(couponActivityMapper, this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateStatus(List<String> ids, Long startTime, Long endTime) {
        return promotionLifecycle.updateStatus(couponActivityMapper, this, ids, startTime, endTime);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removePromotions(List<String> ids) {
        return promotionLifecycle.removePromotions(couponActivityMapper, this, ids);
    }

    @Override
    public void checkStatus(CouponActivity promotions) {
        promotionLifecycle.checkStatus(this, promotions);
    }

    @Override
    public CouponActivityVO getCouponActivityVO(String couponActivityId) {
        CouponActivity couponActivity = this.getById(couponActivityId);
        return new CouponActivityVO(couponActivity, couponActivityItemService.getCouponActivityItemListVO(couponActivityId));
    }

    @Override
    public IPage<CouponActivity> getByPage(PageVO pageVO, CouponActivity couponActivity) {
        return couponActivityMapper.selectPage(PageUtil.initPage(pageVO), PageUtil.initWrapper(couponActivity));
    }

    @Override
    public void specify(CouponActivity couponActivity) {
        issueSupport.scheduleSpecify(couponActivity);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void specifyCoupon(String couponActivityId) {
        CouponActivity couponActivity = this.getById(couponActivityId);
        issueSupport.issueSpecifyCoupon(couponActivity);
    }

    @Override
    public void initPromotion(CouponActivity promotions) {
        CouponActivityService.super.initPromotion(promotions);
        if (promotions instanceof CouponActivityDTO couponActivityDTO) {
            if (couponActivityDTO.getMemberDTOS() != null && !couponActivityDTO.getMemberDTOS().isEmpty()) {
                couponActivityDTO.setActivityScopeInfo(JSONUtil.toJsonStr(couponActivityDTO.getMemberDTOS()));
            }
        }
    }

    @Override
    public void checkPromotions(CouponActivity couponActivity) {
        if (couponActivity instanceof CouponActivityDTO couponActivityDTO) {
            if (CouponActivitySendTypeEnum.DESIGNATED.name().equals(couponActivity.getActivityScope())
                    && couponActivityDTO.getMemberDTOS().isEmpty()) {
                throw new ServiceException(ResultCode.COUPON_ACTIVITY_MEMBER_ERROR);
            }
            checkCouponActivityItem(couponActivityDTO.getCouponActivityItems());
        }
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updatePromotionsGoods(CouponActivity couponActivity) {
        boolean result = promotionLifecycle.updatePromotionsGoods(this, couponActivity);
        if (couponActivity instanceof CouponActivityDTO couponActivityDTO
                && !PromotionsStatusEnum.CLOSE.name().equals(couponActivity.getPromotionStatus())
                && PromotionsScopeTypeEnum.PORTION_GOODS.name().equals(couponActivity.getScopeType())) {
            for (CouponActivityItem couponActivityItem : couponActivityDTO.getCouponActivityItems()) {
                couponActivityItem.setActivityId(couponActivityDTO.getId());
            }
            result = couponActivityItemService.saveBatch(couponActivityDTO.getCouponActivityItems());
        }
        return result;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateGoodsIndex(CouponActivity couponActivity) {
        switch (CouponActivityTypeEnum.valueOf(couponActivity.getCouponActivityType())) {
            case SPECIFY -> {
                specify(couponActivity);
                resetCache(couponActivity.getCouponActivityType());
            }
            case INVITE_NEW, AUTO_COUPON, REGISTERED, COUPON_PACKAGE -> resetCache(couponActivity.getCouponActivityType());
        }
    }

    @Override
    public List<MemberCoupon> trigger(CouponActivityTrigger couponActivityTrigger) {
        List<CouponActivityVO> couponActivities = currentCouponActivity(couponActivityTrigger.getCouponActivityTypeEnum().name());
        if (couponActivityTrigger.getCouponActivityTypeEnum() == CouponActivityTypeEnum.AUTO_COUPON
                || couponActivityTrigger.getCouponActivityTypeEnum() == CouponActivityTypeEnum.SPECIFY) {
            couponActivities = memberCouponSignService.receiveCoupon(couponActivities);
        }
        log.info("当前用户的优惠券活动信息:{}", couponActivityTrigger);
        log.info("当前进行的优惠券活动:{}", couponActivities);
        List<CouponActivityItemVO> couponActivityItemVOS = new ArrayList<>();
        couponActivities.forEach(item -> couponActivityItemVOS.addAll(item.getCouponActivityItems()));

        AuthUser authUser = new AuthUser();
        authUser.setId(couponActivityTrigger.getUserId());
        authUser.setNickName(couponActivityTrigger.getNickName());
        return issueSupport.sendCoupon(authUser, couponActivityItemVOS);
    }

    @Override
    public CouponPackageVO getCouponPackageDetail(String couponActivityId) {
        return packageSupport.getCouponPackageDetail(this.getById(couponActivityId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public List<MemberCoupon> receiveCouponPackage(String couponActivityId) {
        return packageSupport.receiveCouponPackage(this.getById(couponActivityId));
    }

    @Override
    public CouponPackageQrCodeVO getCouponPackageQrCode(String couponActivityId, String h5BaseUrl) {
        return packageSupport.getCouponPackageQrCode(couponActivityId, this.getById(couponActivityId), h5BaseUrl);
    }

    @Override
    public PromotionTypeEnum getPromotionType() {
        return PromotionTypeEnum.COUPON_ACTIVITY;
    }

    /**
     * 缓存 key 生成策略。
     *
     * @param couponActivityType 优惠券活动类型
     * @return 缓存 key
     */
    private String cacheKey(String couponActivityType) {
        return CachePrefix.CURRENT_COUPON_ACTIVITY.getPrefix() + couponActivityType;
    }

    /**
     * 查询当前进行中的指定类型优惠券活动。
     *
     * @param couponActivityType 优惠券活动类型
     * @return 当前进行中的活动列表
     */
    private List<CouponActivityVO> currentCouponActivity(String couponActivityType) {
        List<CouponActivityVO> couponActivityList = cache.get(cacheKey(couponActivityType));
        if (couponActivityList == null) {
            return ongoingActivities(resetCache(couponActivityType));
        }
        return ongoingActivities(couponActivityList);
    }

    /**
     * 从生效的活动优惠券中过滤出正在进行的活动列表。
     *
     * @param activityVOS 活动列表
     * @return 正在进行中的活动列表
     */
    private List<CouponActivityVO> ongoingActivities(List<CouponActivityVO> activityVOS) {
        if (activityVOS == null || activityVOS.isEmpty()) {
            return new ArrayList<>();
        }
        return activityVOS.stream()
                .filter(item -> PromotionsStatusEnum.START.name().equals(item.getPromotionStatus()))
                .collect(Collectors.toList());
    }

    /**
     * 刷新缓存中的优惠券活动信息。
     *
     * @param couponActivityType 优惠券活动类型
     * @return 刷新后的活动列表
     */
    private List<CouponActivityVO> resetCache(String couponActivityType) {
        LambdaQueryWrapper<CouponActivity> lambdaQueryWrapper = new LambdaQueryWrapper<>();
        lambdaQueryWrapper.gt(CouponActivity::getEndTime, new Date());
        lambdaQueryWrapper.eq(CouponActivity::getActivityScope, CouponActivitySendTypeEnum.ALL);
        lambdaQueryWrapper.eq(CouponActivity::getCouponActivityType, couponActivityType);

        List<CouponActivity> couponActivities = list(lambdaQueryWrapper);
        List<CouponActivityVO> couponActivityVOS = new ArrayList<>();
        for (CouponActivity couponActivity : couponActivities) {
            couponActivityVOS.add(new CouponActivityVO(couponActivity,
                    couponActivityItemService.getCouponActivityItemListVO(couponActivity.getId())));
        }
        cache.put(cacheKey(couponActivityType), couponActivityVOS);
        return couponActivityVOS;
    }

    /**
     * 检查优惠券活动关联子项数量及每项派发张数是否合法。
     *
     * @param couponActivityItems 优惠券活动子项列表
     */
    private void checkCouponActivityItem(List<CouponActivityItem> couponActivityItems) {
        if (couponActivityItems.isEmpty()) {
            throw new ServiceException(ResultCode.COUPON_ACTIVITY_ITEM_ERROR);
        } else if (couponActivityItems.size() > 10) {
            throw new ServiceException(ResultCode.COUPON_ACTIVITY_ITEM_MUST_NUM_ERROR);
        } else {
            for (CouponActivityItem item : couponActivityItems) {
                if (item.getNum() == null || item.getNum() <= 0) {
                    throw new ServiceException(ResultCode.COUPON_ACTIVITY_ITEM_NUM_ERROR);
                }
                if (item.getNum() > 2) {
                    throw new ServiceException(ResultCode.COUPON_ACTIVITY_ITEM_NUM_MAX_VALUE_2);
                }
            }
        }
    }
}
