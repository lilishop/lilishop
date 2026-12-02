package cn.lili.modules.promotion.support;

import cn.hutool.json.JSONArray;
import cn.hutool.json.JSONUtil;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.CouponActivity;
import cn.lili.modules.promotion.entity.dos.CouponActivityItem;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.enums.CouponActivitySendTypeEnum;
import cn.lili.modules.promotion.entity.enums.MemberCouponStatusEnum;
import cn.lili.modules.promotion.service.CouponActivityItemService;
import cn.lili.modules.promotion.service.CouponService;
import cn.lili.modules.promotion.service.MemberCouponService;
import cn.lili.modules.promotion.tools.PromotionTools;
import cn.lili.trigger.enums.DelayTypeEnums;
import cn.lili.trigger.interfaces.TimeTrigger;
import cn.lili.trigger.message.CouponActivityMessage;
import cn.lili.trigger.model.TimeExecuteConstant;
import cn.lili.trigger.model.TimeTriggerMsg;
import cn.lili.trigger.util.DelayQueueTools;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * 优惠券活动发券调度与执行支撑组件。
 * 负责精准发券延时任务注册、按会员范围分批派券以及批量生成会员优惠券并扣减发行量。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class CouponActivityIssueSupport {

    /** 优惠券服务 */
    private final CouponService couponService;

    /** 会员优惠券服务 */
    private final MemberCouponService memberCouponService;

    /** 优惠券活动关联项服务 */
    private final CouponActivityItemService couponActivityItemService;

    /** 会员服务 */
    private final MemberService memberService;

    /** 延时任务触发器 */
    private final TimeTrigger timeTrigger;

    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    /**
     * 为精准发券活动注册到点执行的延时任务；开始时间为空表示活动关闭，直接跳过。
     *
     * @param couponActivity 优惠券活动实体
     */
    public void scheduleSpecify(CouponActivity couponActivity) {
        if (couponActivity.getStartTime() == null) {
            return;
        }
        TimeTriggerMsg timeTriggerMsg = new TimeTriggerMsg(
                TimeExecuteConstant.COUPON_ACTIVITY_EXECUTOR,
                couponActivity.getStartTime().getTime(),
                CouponActivityMessage.builder().couponActivityId(couponActivity.getId()).build(),
                DelayQueueTools.wrapperUniqueKey(DelayTypeEnums.COUPON_ACTIVITY, couponActivity.getId()),
                messageTopicProperties.getPromotionTopic());
        timeTrigger.addDelay(timeTriggerMsg);
    }

    /**
     * 执行指定会员精准发券：按每批 100 名会员分组派发活动关联的优惠券项。
     *
     * @param couponActivity 优惠券活动实体
     */
    @Transactional(rollbackFor = Exception.class)
    public void issueSpecifyCoupon(CouponActivity couponActivity) {
        List<Map<String, Object>> members = getMemberList(couponActivity);
        // 指定客户发券立即发送；全体客户发券在活动期间由用户登录首页触发自动领取。
        if (CouponActivitySendTypeEnum.DESIGNATED.name().equals(couponActivity.getActivityScope())) {
            List<List<Map<String, Object>>> memberGroups = new ArrayList<>();
            int batchCount = members.size() / 100 + (members.size() % 100 == 0 ? 0 : 1);
            for (int i = 0; i < batchCount; i++) {
                int endPoint = Math.min(100 + (i * 100), members.size());
                memberGroups.add(members.subList(i * 100, endPoint));
            }
            List<CouponActivityItem> couponActivityItems = couponActivityItemService.getCouponActivityList(couponActivity.getId());
            for (List<Map<String, Object>> memberList : memberGroups) {
                sendCouponToMembers(memberList, couponActivityItems);
            }
        }
    }

    /**
     * 为指定用户批量发放活动优惠券，并同步累加每张模板券的已领取数量。
     *
     * @param authUser            发放目标用户
     * @param couponActivityItems 优惠券活动子项列表
     * @return 成功发放的会员优惠券列表
     */
    public List<MemberCoupon> sendCoupon(AuthUser authUser, List<? extends CouponActivityItem> couponActivityItems) {
        List<MemberCoupon> finalCoupons = new ArrayList<>();
        for (CouponActivityItem couponActivityItem : couponActivityItems) {
            Coupon coupon = couponService.getById(couponActivityItem.getCouponId());
            if (coupon != null) {
                int activitySendNum = couponActivityItem.getNum();
                List<MemberCoupon> memberCouponList = new ArrayList<>();
                for (int i = 1; i <= activitySendNum; i++) {
                    MemberCoupon memberCoupon = new MemberCoupon(coupon);
                    memberCoupon.setMemberId(authUser.getId());
                    memberCoupon.setMemberName(authUser.getNickName());
                    memberCoupon.setMemberCouponStatus(MemberCouponStatusEnum.NEW.name());
                    memberCoupon.setPlatformFlag(PromotionTools.PLATFORM_ID.equals(coupon.getStoreId()));
                    memberCouponList.add(memberCoupon);
                }
                finalCoupons.addAll(memberCouponList);
                memberCouponService.saveBatch(memberCouponList);
                couponService.receiveCoupon(couponActivityItem.getCouponId(), memberCouponList.size());
            } else {
                log.error("赠送优惠券失败,当前优惠券不存在:{}", couponActivityItem.getCouponId());
            }
        }
        return finalCoupons;
    }

    /**
     * 遍历一批会员信息逐个派发优惠券。
     *
     * @param memberList          会员基础字段列表（含 id、nick_name）
     * @param couponActivityItems 优惠券活动子项列表
     */
    private void sendCouponToMembers(List<Map<String, Object>> memberList, List<CouponActivityItem> couponActivityItems) {
        for (Map<String, Object> map : memberList) {
            AuthUser authUser = new AuthUser();
            authUser.setId(map.get("id").toString());
            authUser.setNickName(map.get("nick_name").toString());
            sendCoupon(authUser, couponActivityItems);
        }
    }

    /**
     * 解析精准发券活动配置的会员范围并查询会员基础字段。
     *
     * @param couponActivity 优惠券活动实体
     * @return 会员基础字段列表
     */
    private List<Map<String, Object>> getMemberList(CouponActivity couponActivity) {
        List<String> ids = new ArrayList<>();
        String scopeInfo = couponActivity.getActivityScopeInfo();
        try {
            JSONArray array = JSONUtil.parseArray(scopeInfo);
            ids = array.toList(Map.class).stream().map(i -> i.get("id").toString()).collect(Collectors.toList());
        } catch (Exception ignore) {
            // 非数组或格式错误时忽略，保持 ids 为空列表
        }
        return memberService.listFieldsByMemberIds("id,nick_name", ids);
    }
}
