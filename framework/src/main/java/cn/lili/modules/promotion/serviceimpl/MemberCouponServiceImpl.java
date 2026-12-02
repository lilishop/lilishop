package cn.lili.modules.promotion.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.cache.Cache;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.live.entity.dos.LiveCoupon;
import cn.lili.modules.live.entity.dos.LiveRoom;
import cn.lili.modules.live.entity.enums.LiveStautsEnum;
import cn.lili.modules.live.support.LiveCouponReadSupport;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.dto.search.MemberCouponSearchParams;
import cn.lili.modules.promotion.entity.enums.CouponGetEnum;
import cn.lili.modules.promotion.entity.enums.MemberCouponStatusEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.entity.vos.MemberCouponVO;
import cn.lili.modules.promotion.mapper.MemberCouponMapper;
import cn.lili.modules.promotion.service.MemberCouponService;
import cn.lili.modules.promotion.support.CouponReceiveSupport;
import cn.lili.modules.promotion.tools.PromotionTools;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.cache.annotation.CacheConfig;
import org.springframework.cache.annotation.CacheEvict;
import org.springframework.cache.annotation.Cacheable;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.util.*;

/**
 * 客户优惠券业务层实现
 * 优惠券发行量更新与直播资格数据读取复用独立组件，不反向依赖优惠券或直播业务服务。
 *
 * @author Chopper
 * @since 2020/8/21
 */
@Service
@CacheConfig(cacheNames = "{MemberCoupon}")
@RequiredArgsConstructor
public class MemberCouponServiceImpl implements MemberCouponService {

    /** 会员优惠券持久层 */
    private final MemberCouponMapper memberCouponMapper;

    /** 优惠券领取支撑组件 */
    private final CouponReceiveSupport couponReceive;

    /** 缓存服务 */
    private final Cache cache;

    /** 直播优惠券只读支撑组件 */
    private final LiveCouponReadSupport liveCouponReads;

    @Override
    public MemberCoupon getById(String id) {
        return memberCouponMapper.selectById(id);
    }

    @Override
    public boolean save(MemberCoupon entity) {
        return memberCouponMapper.insert(entity) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveBatch(Collection<MemberCoupon> entities) {
        if (entities == null || entities.isEmpty()) {
            return true;
        }
        for (MemberCoupon entity : entities) {
            memberCouponMapper.insert(entity);
        }
        return true;
    }

    @Override
    public boolean update(Wrapper<MemberCoupon> updateWrapper) {
        return memberCouponMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public boolean remove(Wrapper<MemberCoupon> queryWrapper) {
        return memberCouponMapper.delete(queryWrapper) > 0;
    }

    @Override
    @CacheEvict(key = "#memberId")
    @Transactional(rollbackFor = Exception.class)
    public MemberCoupon grantClassificationCoupon(String couponId, String memberId, String memberName) {
        Coupon coupon = couponReceive.lockCoupon(couponId);
        if (coupon == null || !PromotionTools.PLATFORM_ID.equals(coupon.getStoreId())) {
            throw new ServiceException(ResultCode.COUPON_NOT_EXIST);
        }
        return receiverCoupon(couponId, memberId, memberName, coupon, null, null);
    }

    @Override
    public void checkCouponLimit(String couponId, String memberId) {
        // 券行锁与当前领取记录读取共用领取事务，防止旧一致性快照导致并发限领失效。
        Coupon coupon = couponReceive.lockCoupon(couponId);
        if (coupon == null) throw new ServiceException(ResultCode.COUPON_NOT_EXIST);
        long haveCoupons = memberCouponMapper.lockReceivedIds(couponId, memberId).size();
        if (!PromotionsStatusEnum.START.name().equals(coupon.getPromotionStatus())) {
            throw new ServiceException(ResultCode.COUPON_RECEIVE_ERROR);
        }
        if (coupon.getPublishNum() != 0 && coupon.getReceivedNum() >= coupon.getPublishNum()) {
            throw new ServiceException(ResultCode.COUPON_NUM_INSUFFICIENT_ERROR);
        }
        // 活动赠送/兑换券不按券模板每人限领数限制，由具体活动规则自行控制限领次数。
        if (!CouponGetEnum.ACTIVITY.name().equals(coupon.getGetType())
                && !coupon.getCouponLimitNum().equals(0)
                && haveCoupons >= coupon.getCouponLimitNum()) {
            throw new ServiceException(ResultCode.COUPON_LIMIT_ERROR, "此优惠券最多领取" + coupon.getCouponLimitNum() + "张");
        }
    }

    /**
     * 领取优惠券
     *
     * @param couponId   优惠券编号
     * @param memberId   客户
     * @param memberName 客户名称
     */
    @Override
    @CacheEvict(key = "#memberId")
    @Transactional(rollbackFor = Exception.class)
    public void receiveBuyerCoupon(String couponId, String memberId, String memberName) {
        Coupon coupon = couponReceive.lockCoupon(couponId);
        if (coupon == null) {
            throw new ServiceException(ResultCode.COUPON_NOT_EXIST);
        }
        if (!CouponGetEnum.FREE.name().equals(coupon.getGetType())) {
            throw new ServiceException(ResultCode.COUPON_DO_NOT_RECEIVER);
        }
        this.receiverCoupon(couponId, memberId, memberName, coupon, null, null);
    }

    @Override
    @CacheEvict(key = "#memberId")
    @Transactional(rollbackFor = Exception.class)
    public MemberCoupon receiveLiveBuyerCoupon(String couponId, String liveRoomId, String memberId, String memberName) {
        LiveRoom liveRoom = liveCouponReads.getLiveRoomById(liveRoomId);
        if (liveRoom == null) {
            throw new ServiceException(ResultCode.LIVE_ROOM_NOT_EXIST);
        }
        if (!LiveStautsEnum.LIVING.name().equals(liveRoom.getLiveStatus())) {
            throw new ServiceException(ResultCode.LIVE_COUPON_RECEIVE_ERROR);
        }
        LiveCoupon liveCoupon = liveCouponReads.getByLiveRoomIdAndCouponId(liveRoomId, couponId);
        if (liveCoupon == null) {
            throw new ServiceException(ResultCode.LIVE_COUPON_NOT_EXIST);
        }
        Coupon coupon = couponReceive.lockCoupon(couponId);
        if (coupon == null) {
            throw new ServiceException(ResultCode.COUPON_NOT_EXIST);
        }
        if (!CouponGetEnum.FREE.name().equals(coupon.getGetType())) {
            throw new ServiceException(ResultCode.COUPON_DO_NOT_RECEIVER);
        }
        String liveRoomName = CharSequenceUtil.isNotEmpty(liveCoupon.getLiveRoomName())
                ? liveCoupon.getLiveRoomName() : liveRoom.getTitle();
        return this.receiverCoupon(couponId, memberId, memberName, coupon, liveRoomId, liveRoomName);
    }

    @Override
    @CacheEvict(key = "#memberId")
    @Transactional(rollbackFor = Exception.class)
    public void receiveCoupon(String couponId, String memberId, String memberName) {
        Coupon coupon = couponReceive.lockCoupon(couponId);
        if (coupon != null) {
            this.receiverCoupon(couponId, memberId, memberName, coupon, null, null);
        } else {
            throw new ServiceException(ResultCode.COUPON_NOT_EXIST);
        }
    }

    @Override
    public IPage<MemberCoupon> getMemberCoupons(MemberCouponSearchParams param, PageVO pageVo) {
        QueryWrapper<MemberCoupon> queryWrapper = param.queryWrapper();
        Page<MemberCoupon> page = memberCouponMapper.selectPage(PageUtil.initPage(pageVo), queryWrapper);
        if (containsExpiredCoupon(page.getRecords())) {
            this.expireInvalidMemberCoupon(param.getMemberId());
            return memberCouponMapper.selectPage(PageUtil.initPage(pageVo), queryWrapper);
        }
        return page;
    }

    @Override
    public List<MemberCoupon> getMemberCoupons(MemberCouponSearchParams param) {
        List<MemberCoupon> list = memberCouponMapper.selectList(param.queryWrapper());
        if (containsExpiredCoupon(list)) {
            this.expireInvalidMemberCoupon(param.getMemberId());
            return memberCouponMapper.selectList(param.queryWrapper());
        }
        return list;
    }

    @Override
    @Cacheable(key = "#memberId")
    public List<MemberCoupon> getMemberCoupons(String memberId) {
        MemberCouponSearchParams searchParams = new MemberCouponSearchParams();
        searchParams.setMemberId(Objects.requireNonNull(UserContext.getCurrentUser()).getId());
        searchParams.setMemberCouponStatus(MemberCouponStatusEnum.NEW.name());
        searchParams.setPromotionStatus(PromotionsStatusEnum.START.name());
        return this.getMemberCoupons(searchParams);
    }

    @Override
    public IPage<MemberCoupon> getMemberCouponsByCanUse(MemberCouponSearchParams param, BigDecimal totalPrice, PageVO pageVo) {
        LambdaQueryWrapper<MemberCoupon> queryWrapper = new LambdaQueryWrapper<>();
        List<String> storeIds = new ArrayList<>(Arrays.asList(param.getStoreId().split(",")));
        storeIds.add(PromotionTools.PLATFORM_ID);
        queryWrapper.in(MemberCoupon::getStoreId, storeIds);
        queryWrapper.eq(MemberCoupon::getMemberId, param.getMemberId());
        queryWrapper.and(
                i -> i.like(MemberCoupon::getScopeId, param.getScopeId())
                        .or(j -> j.eq(MemberCoupon::getScopeType, PromotionsScopeTypeEnum.ALL.name())));
        queryWrapper.eq(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.NEW.name());
        queryWrapper.le(MemberCoupon::getConsumeThreshold, totalPrice);
        queryWrapper.ge(MemberCoupon::getEndTime, new Date());
        return memberCouponMapper.selectPage(PageUtil.initPage(pageVo), queryWrapper);
    }

    @Override
    public List<MemberCoupon> getCurrentGoodsCanUse(String memberId, List<String> couponIds, BigDecimal totalPrice) {
        LambdaQueryWrapper<MemberCoupon> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(MemberCoupon::getMemberId, memberId);
        queryWrapper.eq(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.NEW.name());
        queryWrapper.in(MemberCoupon::getCouponId, couponIds);
        queryWrapper.ne(MemberCoupon::getScopeType, PromotionsScopeTypeEnum.ALL.name());
        queryWrapper.le(MemberCoupon::getConsumeThreshold, totalPrice);
        queryWrapper.ge(MemberCoupon::getEndTime, new Date());
        return memberCouponMapper.selectList(queryWrapper);
    }

    @Override
    public List<MemberCoupon> getAllScopeMemberCoupon(String memberId, List<String> storeId) {
        LambdaQueryWrapper<MemberCoupon> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(MemberCoupon::getMemberId, memberId);
        queryWrapper.eq(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.NEW.name());
        queryWrapper.eq(MemberCoupon::getScopeType, PromotionsScopeTypeEnum.ALL.name());
        queryWrapper.ge(MemberCoupon::getEndTime, new Date()).and(i -> i.in(MemberCoupon::getStoreId, storeId).or(j -> j.eq(MemberCoupon::getPlatformFlag, true)));
        return memberCouponMapper.selectList(queryWrapper);
    }

    @Override
    public MemberCoupon getMemberCoupon(MemberCouponSearchParams param) {
        List<MemberCoupon> list = memberCouponMapper.selectList(param.queryWrapper());
        return list == null || list.isEmpty() ? null : list.get(0);
    }

    @Override
    public long getMemberCouponsNum() {
        AuthUser authUser = Objects.requireNonNull(UserContext.getCurrentUser());
        QueryWrapper<MemberCoupon> queryWrapper = Wrappers.query();
        queryWrapper.eq("member_id", authUser.getId());
        queryWrapper.eq("member_coupon_status", MemberCouponStatusEnum.NEW.name());
        queryWrapper.eq("delete_flag", false);
        Long total = memberCouponMapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }


    @Override
    @CacheEvict(key = "#memberId")
    @Transactional(rollbackFor = Exception.class)
    public void used(String memberId, List<String> ids) {
        if (ids != null && !ids.isEmpty()) {
            List<MemberCoupon> memberCoupons = memberCouponMapper.selectBatchIds(ids);

            //如果查出来的优惠券数量不一致
            if (memberCoupons.size() != ids.size()) {
                throw new ServiceException(ResultCode.COUPON_EXPIRED);
            }
            //循环处理
            memberCoupons.forEach(item -> {
                if (!item.getMemberCouponStatus().equals(MemberCouponStatusEnum.NEW.name())) {
                    throw new ServiceException(ResultCode.COUPON_EXPIRED);
                }
                item.setMemberCouponStatus(MemberCouponStatusEnum.USED.name());
                item.setConsumptionTime(new Date());
            });

            for (MemberCoupon item : memberCoupons) {
                memberCouponMapper.updateById(item);
            }
        }
    }

    /**
     * 作废当前客户优惠券
     *
     * @param id id
     */
    @Override
    @CacheEvict(key = "#memberId")
    @Transactional(rollbackFor = Exception.class)
    public void cancellation(String memberId, String id) {
        LambdaUpdateWrapper<MemberCoupon> updateWrapper = new LambdaUpdateWrapper<>();
        updateWrapper.eq(MemberCoupon::getId, id);
        updateWrapper.set(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.CLOSED.name());
        this.update(updateWrapper);
    }

    /**
     * 关闭客户优惠券
     *
     * @param couponIds 优惠券id集合
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public void closeMemberCoupon(List<String> couponIds) {
        LambdaUpdateWrapper<MemberCoupon> memberCouponLambdaUpdateWrapper = new LambdaUpdateWrapper<MemberCoupon>()
                .in(MemberCoupon::getCouponId, couponIds)
                .set(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.CLOSED.name());
        this.cache.vagueDel("{MemberCoupon}");
        this.update(memberCouponLambdaUpdateWrapper);
    }

    @Override
    public boolean recoveryMemberCoupon(List<String> memberCouponIds) {
        LambdaUpdateWrapper<MemberCoupon> updateWrapper = new LambdaUpdateWrapper<>();
        updateWrapper.in(MemberCoupon::getId, memberCouponIds);
        updateWrapper.set(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.NEW.name());
        updateWrapper.set(MemberCoupon::getConsumptionTime, null);
        return this.update(updateWrapper);
    }

    @Override
    public void voidCoupon(String couponId) {
        LambdaUpdateWrapper<MemberCoupon> updateWrapper = new LambdaUpdateWrapper<>();
        updateWrapper.in(MemberCoupon::getCouponId, couponId);
        updateWrapper.set(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.CLOSED.name());
        updateWrapper.set(MemberCoupon::getDeleteFlag, true);
        this.update(updateWrapper);
    }

    @Override
    public Page<MemberCouponVO> getMemberCouponsPage(Page<MemberCoupon> page, MemberCouponSearchParams param) {
        QueryWrapper<MemberCouponVO> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq(CharSequenceUtil.isNotEmpty(param.getMemberId()), "mc.member_id", param.getMemberId());
        queryWrapper.eq(CharSequenceUtil.isNotEmpty(param.getStoreId()), "c.store_id", param.getStoreId());
        queryWrapper.like(CharSequenceUtil.isNotEmpty(param.getMemberName()), "mc.member_name", param.getMemberName());
        queryWrapper.eq(CharSequenceUtil.isNotEmpty(param.getCouponId()), "mc.coupon_id", param.getCouponId());
        queryWrapper.like(CharSequenceUtil.isNotEmpty(param.getCouponName()), "c.coupon_name", param.getCouponName());
        queryWrapper.eq(CharSequenceUtil.isNotEmpty(param.getGetType()), "mc.get_type", param.getGetType());
        queryWrapper.eq(CharSequenceUtil.isNotEmpty(param.getScopeType()), "mc.scope_type", param.getPromotionStatus());
        queryWrapper.eq(CharSequenceUtil.isNotEmpty(param.getCouponType()), "mc.coupon_type", param.getCouponType());
        queryWrapper.eq(CharSequenceUtil.isNotEmpty(param.getMemberCouponStatus()), "mc.member_coupon_status", param.getMemberCouponStatus());
        if (param.getStartTime() != null) {
            queryWrapper.ge("mc.start_time", new Date(param.getStartTime()));
        }
        if (param.getEndTime() != null) {
            queryWrapper.le("mc.end_time", new Date(param.getEndTime()));
        }
        return memberCouponMapper.getMemberCoupons(page, queryWrapper);
    }

    @Override
    public long getMemberCouponNum(String memberId, String couponId) {
        LambdaQueryWrapper<MemberCoupon> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(MemberCoupon::getMemberId, memberId);
        queryWrapper.eq(MemberCoupon::getCouponId, couponId);
        Long total = memberCouponMapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }

    @Override
    public IPage<MemberCoupon> pageByCouponId(String couponId, PageVO pageVO) {
        LambdaQueryWrapper<MemberCoupon> wrapper = new LambdaQueryWrapper<MemberCoupon>()
                .eq(MemberCoupon::getCouponId, couponId);
        return memberCouponMapper.selectPage(PageUtil.initPage(pageVO), wrapper);
    }

    /**
     * 清除无效的客户优惠券
     *
     * @return 是否操作成功
     */
    @Override
    @CacheEvict(key = "#memberId")
    public boolean expireInvalidMemberCoupon(String memberId) {
        //将过期优惠券变更为过期状体
        LambdaUpdateWrapper<MemberCoupon> updateWrapper = new LambdaUpdateWrapper<MemberCoupon>()
                .eq(CharSequenceUtil.isNotEmpty(memberId), MemberCoupon::getMemberId, memberId)
                .eq(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.NEW.name())
                .le(MemberCoupon::getEndTime, new Date())
                .set(MemberCoupon::getMemberCouponStatus, MemberCouponStatusEnum.EXPIRE.name());
        return this.update(updateWrapper);
    }

    /**
     * 判断查询结果中是否存在结束时间早于当前时间的券，保留原有到期边界。
     *
     * @param coupons 查询到的会员券列表，可为null
     * @return 存在到期券时为true
     */
    private boolean containsExpiredCoupon(List<MemberCoupon> coupons) {
        if (coupons == null || coupons.isEmpty()) {
            return false;
        }
        Date now = new Date();
        return coupons.stream().anyMatch(coupon -> coupon.getEndTime() != null && coupon.getEndTime().before(now));
    }

    /**
     * 检查用户领券限制、原子增加已领数量后保存会员券，沿用公开领券入口的事务和缓存失效规则。
     * 发行量更新或会员券写入失败时由入口事务回滚；直播来源信息随会员券保存。
     *
     * @param couponId 优惠券主键
     * @param memberId 领券会员主键
     * @param memberName 领券会员名称
     * @param coupon 用于会员券快照的优惠券
     * @param liveRoomId 来源直播间主键，非直播领券时为null
     * @param liveRoomName 来源直播间名称，非直播领券时为null
     * @return 已保存的会员券
     */
    private MemberCoupon receiverCoupon(String couponId, String memberId, String memberName, Coupon coupon,
                                          String liveRoomId, String liveRoomName) {
        this.checkCouponLimit(couponId, memberId);
        // 先原子增加已领数量，由发行量上限约束防止超发；不足时抛错，由入口事务回滚。
        couponReceive.receiveCoupon(couponId, 1);
        MemberCoupon memberCoupon = new MemberCoupon(coupon);
        memberCoupon.setMemberId(memberId);
        memberCoupon.setMemberName(memberName);
        memberCoupon.setMemberCouponStatus(MemberCouponStatusEnum.NEW.name());
        memberCoupon.setPlatformFlag((PromotionTools.PLATFORM_ID).equals(coupon.getStoreId()));
        memberCoupon.setLiveRoomId(liveRoomId);
        memberCoupon.setLiveRoomName(liveRoomName);
        memberCouponMapper.insert(memberCoupon);
        return memberCoupon;
    }
}
