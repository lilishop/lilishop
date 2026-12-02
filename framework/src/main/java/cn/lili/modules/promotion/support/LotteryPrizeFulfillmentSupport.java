package cn.lili.modules.promotion.support;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dos.MemberPointsHistory;
import cn.lili.modules.member.entity.enums.PointTypeEnum;
import cn.lili.modules.member.mapper.MemberPointsHistoryMapper;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import cn.lili.modules.promotion.entity.dos.LotteryPrize;
import cn.lili.modules.promotion.entity.dos.LotteryRecord;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.dto.LotteryClaimReadyEvent;
import cn.lili.modules.promotion.entity.enums.MemberCouponStatusEnum;
import cn.lili.modules.promotion.mapper.CouponMapper;
import cn.lili.modules.promotion.mapper.LotteryClaimMapper;
import cn.lili.modules.promotion.service.MemberCouponService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.beans.BeanUtils;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.stereotype.Component;

import java.math.RoundingMode;
import java.time.Duration;
import java.time.LocalDate;
import java.time.ZoneId;
import java.util.Collections;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * 平台抽奖奖品履约支撑组件。
 * 统一处理抽奖积分扣减与奖励入账、活动优惠券校验与发券、商品中奖领奖凭据创建及批量履约视图组装。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Component
@RequiredArgsConstructor
public class LotteryPrizeFulfillmentSupport {

    private static final ZoneId ZONE = ZoneId.of("Asia/Shanghai");

    /** 会员服务 */
    private final MemberService memberService;

    /** 会员积分流水持久层 */
    private final MemberPointsHistoryMapper histories;

    /** 优惠券持久层 */
    private final CouponMapper couponLocks;

    /** 会员优惠券服务 */
    private final MemberCouponService memberCoupons;

    /** 优惠券领取支撑组件 */
    private final CouponReceiveSupport receive;

    /** 抽奖领奖记录持久层 */
    private final LotteryClaimMapper claims;

    /** 抽奖奖品订单支撑组件 */
    private final LotteryOrderSupport lotteryOrders;

    /** 应用事件发布器 */
    private final ApplicationEventPublisher events;

    /**
     * 锁定并校验配置或发布阶段的平台活动优惠券是否有效。
     *
     * @param couponId 优惠券模板 ID
     * @param now      当前业务时刻
     * @param message  校验失败时的错误提示
     */
    public void validateCouponForConfig(String couponId, Date now, String message) {
        require(validCoupon(couponLocks.lockCoupon(couponId), now, false), message);
    }

    /**
     * 抽奖命中优惠券时锁定模板并校验库存与会员限领资格；
     * 仅资格或发行量不足时返回 null（交由上层回落为谢谢参与），系统异常继续抛出以触发事务回滚。
     *
     * @param couponId 优惠券模板 ID
     * @param memberId 会员 ID
     * @param now      当前业务时刻
     * @return 可发放的已锁定优惠券模板，不可领取时返回 null
     */
    public Coupon tryLockEligibleCoupon(String couponId, String memberId, Date now) {
        Coupon coupon = couponLocks.lockCoupon(couponId);
        if (!validCoupon(coupon, now, true)) {
            return null;
        }
        try {
            memberCoupons.checkCouponLimit(coupon.getId(), memberId);
            return coupon;
        } catch (ServiceException ex) {
            if (!Set.of(ResultCode.COUPON_RECEIVE_ERROR, ResultCode.COUPON_NUM_INSUFFICIENT_ERROR,
                    ResultCode.COUPON_LIMIT_ERROR).contains(ex.getResultCode())) {
                throw ex;
            }
            return null;
        }
    }

    /**
     * 扣减抽奖参与积分并核对积分流水恰好新增一条。
     *
     * @param member       已锁定会员账户
     * @param charge       消耗积分数（正整数）
     * @param activityName 抽奖活动名称
     */
    public void chargeDrawPoints(Member member, long charge, String activityName) {
        String content = "抽奖消耗：参与「" + activityName + "」，消耗" + charge + "积分";
        changePoints(member, charge, PointTypeEnum.REDUCE.name(), "LOTTERY_COST", content);
    }

    /**
     * 发放中奖积分并核对积分流水恰好新增一条；持有会员行锁期间校验余额不溢出。
     *
     * @param member 已锁定会员账户
     * @param result 本次中奖记录
     */
    public void awardPoints(Member member, LotteryRecord result) {
        long points = result.getPoints();
        require(member.getPoint() != null && member.getTotalPoint() != null
                && member.getPoint() <= 9007199254740991L - points
                && member.getTotalPoint() <= 9007199254740991L - points, "会员积分超出支持范围");
        String content = "抽奖奖励：参与「" + result.getActivityName() + "」，获得「" + result.getPrizeName() + "」，奖励" + points + "积分";
        changePoints(member, points, PointTypeEnum.INCREASE.name(), "LOTTERY", content);
    }

    /**
     * 为中奖会员发放一张平台活动优惠券并累加模板已领数量。
     * 动态券从中奖时刻生效，按北京时间包含中奖当日的 N 个自然日至末日 23:59:59.999。
     *
     * @param coupon 已锁定且校验通过的优惠券模板
     * @param member 中奖会员
     * @param now    中奖时刻
     * @param day    北京时间自然日
     * @return 新生成的会员优惠券 ID
     */
    public String issueCoupon(Coupon coupon, Member member, Date now, LocalDate day) {
        receive.receiveCoupon(coupon.getId(), 1);
        MemberCoupon issued = new MemberCoupon(coupon);
        issued.setMemberId(member.getId());
        issued.setMemberName(member.getUsername());
        if ("DYNAMICTIME".equals(coupon.getRangeDayType())) {
            issued.setStartTime(now);
            issued.setEndTime(Date.from(day.plusDays(coupon.getEffectiveDays()).atStartOfDay(ZONE).toInstant().minusMillis(1)));
        }
        issued.setPlatformFlag(true);
        issued.setMemberCouponStatus(MemberCouponStatusEnum.NEW.name());
        require(memberCoupons.save(issued), "优惠券发放失败");
        return issued.getId();
    }

    /**
     * 与中奖事务共同创建 14 天领奖凭据，并发布提交后通知事件。
     *
     * @param result  本次抽奖记录
     * @param prize   命中的商品奖项
     * @param sku     已预留一件库存的商品规格
     * @param member  已锁定的中奖会员
     * @param current 中奖时刻
     */
    public void createClaim(LotteryRecord result, LotteryPrize prize, GoodsSku sku, Member member, Date current) {
        LotteryClaim claim = new LotteryClaim();
        claim.setId(result.getId());
        claim.setMemberId(result.getMemberId());
        claim.setActivityName(result.getActivityName());
        claim.setPrizeName(result.getPrizeName());
        claim.setSkuId(sku.getId());
        claim.setGoodsId(sku.getGoodsId());
        claim.setStoreId(sku.getStoreId());
        claim.setStoreName(sku.getStoreName());
        claim.setMemberName(member.getUsername());
        claim.setSettlementPrice(sku.getPrice().setScale(2, RoundingMode.UNNECESSARY));
        claim.setGoodsName(prize.getGoodsName());
        claim.setGoodsSpecs(prize.getGoodsSpecs());
        claim.setGoodsImage(prize.getGoodsImage());
        claim.setStatus("PENDING_ADDRESS");
        claim.setDeadline(Date.from(current.toInstant().plus(Duration.ofDays(14))));
        require(claims.insert(claim) == 1, "商品领奖记录保存失败");
        result.setClaim(claim);
        events.publishEvent(new LotteryClaimReadyEvent(claim.getId()));
    }

    /**
     * 为单条商品中奖记录附加领奖履约视图，到期投影不修改持久化状态。
     *
     * @param record 抽奖记录
     * @param now    当前业务时刻
     * @return 附带领奖视图后的抽奖记录
     */
    public LotteryRecord attachClaim(LotteryRecord record, Date now) {
        if ("GOODS".equals(record.getPrizeType())) {
            attachClaimView(record, claims.selectById(record.getId()), now);
        }
        return record;
    }

    /**
     * 批量查询并为抽奖记录列表中的商品中奖记录附加领奖履约视图。
     *
     * @param recordList 抽奖记录列表
     * @param now        当前业务时刻
     */
    public void attachClaims(List<LotteryRecord> recordList, Date now) {
        if (recordList == null || recordList.isEmpty()) {
            return;
        }
        List<String> goodsRecordIds = recordList.stream()
                .filter(r -> "GOODS".equals(r.getPrizeType()))
                .map(LotteryRecord::getId)
                .filter(Objects::nonNull)
                .toList();
        if (goodsRecordIds.isEmpty()) {
            return;
        }
        List<LotteryClaim> claimList = claims.selectBatchIds(goodsRecordIds);
        Map<String, LotteryClaim> claimById = (claimList == null ? Collections.<LotteryClaim>emptyList() : claimList)
                .stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(LotteryClaim::getId, Function.identity(), (a, b) -> a));
        for (LotteryRecord record : recordList) {
            if ("GOODS".equals(record.getPrizeType())) {
                attachClaimView(record, claimById.get(record.getId()), now);
            }
        }
    }

    /**
     * 校验活动券归属、有效期和发行库存；发放时禁止固定券尚未生效。
     *
     * @param coupon  已锁定优惠券模板
     * @param now     当前业务时刻
     * @param issuing true 表示发放校验，false 表示配置/发布校验
     * @return 是否符合活动券及当前发放约束
     */
    private boolean validCoupon(Coupon coupon, Date now, boolean issuing) {
        if (coupon == null || Boolean.TRUE.equals(coupon.getDeleteFlag())
                || !"0".equals(coupon.getStoreId()) || !"ACTIVITY".equals(coupon.getGetType())) {
            return false;
        }
        boolean valid = ("DYNAMICTIME".equals(coupon.getRangeDayType())
                && coupon.getEffectiveDays() != null && coupon.getEffectiveDays() >= 1 && coupon.getEffectiveDays() <= 365)
                || ("FIXEDTIME".equals(coupon.getRangeDayType())
                && coupon.getStartTime() != null && coupon.getEndTime() != null
                && coupon.getEndTime().after(now) && (!issuing || !coupon.getStartTime().after(now)));
        return valid && (!issuing || (coupon.getPublishNum() != null && coupon.getReceivedNum() != null
                && (coupon.getPublishNum() == 0 || coupon.getReceivedNum() < coupon.getPublishNum())));
    }

    /**
     * 基于已查询的领奖记录构建脱敏/到期投影视图并回填至抽奖记录。
     *
     * @param record 抽奖记录
     * @param row    领奖持久化记录（可为空）
     * @param now    当前业务时刻
     */
    private void attachClaimView(LotteryRecord record, LotteryClaim row, Date now) {
        if (row == null) {
            return;
        }
        LotteryClaim view = new LotteryClaim();
        BeanUtils.copyProperties(row, view);
        lotteryOrders.attach(view);
        if ("PENDING_ADDRESS".equals(view.getStatus()) && !view.getDeadline().after(now)) {
            view.setStatus("EXPIRED");
        }
        record.setClaim(view);
    }

    /**
     * 复用积分服务执行积分增减，并核对本次业务流水恰好增加一条。
     *
     * @param member  已锁定的会员
     * @param points  正整数积分数量
     * @param type    INCREASE 增加或 REDUCE 减少
     * @param source  积分来源枚举值
     * @param content 可读的积分业务说明
     */
    private void changePoints(Member member, long points, String type, String source, String content) {
        var query = new LambdaQueryWrapper<MemberPointsHistory>()
                .eq(MemberPointsHistory::getMemberId, member.getId())
                .eq(MemberPointsHistory::getPointSource, source)
                .eq(MemberPointsHistory::getContent, content);
        Long before = histories.selectCount(query);
        long beforeCount = before == null ? 0L : before;
        require(Boolean.TRUE.equals(memberService.updateMemberPoint(points, type, member.getId(), content, source)), "积分变更失败");
        Long after = histories.selectCount(query);
        require((after == null ? 0L : after) == beforeCount + 1, "积分流水保存失败");
    }

    /**
     * 不满足业务约束时终止并回滚。
     *
     * @param valid   是否满足业务约束
     * @param message 不满足时的业务说明
     */
    private static void require(boolean valid, String message) {
        if (!valid) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, message);
        }
    }
}
