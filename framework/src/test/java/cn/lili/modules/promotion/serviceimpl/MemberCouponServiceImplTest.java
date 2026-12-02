package cn.lili.modules.promotion.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.live.support.LiveCouponReadSupport;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.enums.CouponGetEnum;
import cn.lili.modules.promotion.entity.enums.CouponRangeDayEnum;
import cn.lili.modules.promotion.entity.enums.MemberCouponStatusEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.mapper.MemberCouponMapper;
import cn.lili.modules.promotion.support.CouponReceiveSupport;
import cn.lili.modules.promotion.tools.PromotionTools;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.util.Collections;
import java.util.Date;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * {@link MemberCouponServiceImpl} 领券核心规则单元测试。
 * <p>
 * 覆盖优惠券存在性、领取方式校验、活动状态、发行量上限、每人限领限制及正常领券落库快照。
 * </p>
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@ExtendWith(MockitoExtension.class)
class MemberCouponServiceImplTest {

    @Mock
    private MemberCouponMapper memberCouponMapper;
    @Mock
    private CouponReceiveSupport couponReceive;
    @Mock
    private Cache cache;
    @Mock
    private LiveCouponReadSupport liveCouponReads;

    private MemberCouponServiceImpl service;

    /**
     * 初始化被测领券服务。
     */
    @BeforeEach
    void setUp() {
        service = new MemberCouponServiceImpl(memberCouponMapper, couponReceive, cache, liveCouponReads);
    }

    /**
     * 优惠券不存在时应拒绝领取且不触发库存扣减或落库。
     */
    @Test
    void receiveCouponThrowsWhenCouponMissing() {
        when(couponReceive.lockCoupon("c-missing")).thenReturn(null);

        ServiceException ex = assertThrows(ServiceException.class,
                () -> service.receiveCoupon("c-missing", "m-1", "张三"));
        assertEquals(ResultCode.COUPON_NOT_EXIST, ex.getResultCode());
        verify(couponReceive, never()).receiveCoupon(any(), any());
        verify(memberCouponMapper, never()).insert(any(MemberCoupon.class));
    }

    /**
     * 买家公开领券入口仅允许领取 FREE 类型优惠券。
     */
    @Test
    void receiveBuyerCouponRejectsNonFreeCoupon() {
        Coupon activityCoupon = buildStartedCoupon(CouponGetEnum.ACTIVITY, 10, 0, 1);
        when(couponReceive.lockCoupon("c-act")).thenReturn(activityCoupon);

        ServiceException ex = assertThrows(ServiceException.class,
                () -> service.receiveBuyerCoupon("c-act", "m-1", "张三"));
        assertEquals(ResultCode.COUPON_DO_NOT_RECEIVER, ex.getResultCode());
        verify(memberCouponMapper, never()).insert(any(MemberCoupon.class));
    }

    /**
     * 优惠券未处于进行中（START）状态时拒绝领取。
     */
    @Test
    void receiveCouponRejectsWhenNotStarted() {
        Coupon ended = buildStartedCoupon(CouponGetEnum.FREE, 10, 0, 1);
        ended.setStartTime(new Date(System.currentTimeMillis() - 7_200_000L));
        ended.setEndTime(new Date(System.currentTimeMillis() - 3_600_000L));
        when(couponReceive.lockCoupon("c-ended")).thenReturn(ended);
        when(memberCouponMapper.lockReceivedIds("c-ended", "m-1")).thenReturn(Collections.emptyList());

        ServiceException ex = assertThrows(ServiceException.class,
                () -> service.receiveCoupon("c-ended", "m-1", "张三"));
        assertEquals(ResultCode.COUPON_RECEIVE_ERROR, ex.getResultCode());
        verify(memberCouponMapper, never()).insert(any(MemberCoupon.class));
    }

    /**
     * 优惠券发行量已领满时拒绝领取。
     */
    @Test
    void receiveCouponRejectsWhenStockExhausted() {
        Coupon exhausted = buildStartedCoupon(CouponGetEnum.FREE, 5, 5, 2);
        when(couponReceive.lockCoupon("c-empty")).thenReturn(exhausted);
        when(memberCouponMapper.lockReceivedIds("c-empty", "m-1")).thenReturn(Collections.emptyList());

        ServiceException ex = assertThrows(ServiceException.class,
                () -> service.receiveCoupon("c-empty", "m-1", "张三"));
        assertEquals(ResultCode.COUPON_NUM_INSUFFICIENT_ERROR, ex.getResultCode());
        verify(memberCouponMapper, never()).insert(any(MemberCoupon.class));
    }

    /**
     * 免费领取券达到每人限领次数时拒绝领取。
     */
    @Test
    void receiveCouponRejectsWhenMemberLimitReached() {
        Coupon limited = buildStartedCoupon(CouponGetEnum.FREE, 10, 1, 1);
        when(couponReceive.lockCoupon("c-limit")).thenReturn(limited);
        when(memberCouponMapper.lockReceivedIds("c-limit", "m-1")).thenReturn(List.of("mc-1"));

        ServiceException ex = assertThrows(ServiceException.class,
                () -> service.receiveCoupon("c-limit", "m-1", "张三"));
        assertEquals(ResultCode.COUPON_LIMIT_ERROR, ex.getResultCode());
        verify(memberCouponMapper, never()).insert(any(MemberCoupon.class));
    }

    /**
     * 活动券不受券模板每人限领数限制，正常原子增加已领数量并落库会员券快照。
     */
    @Test
    void receiveActivityCouponBypassesTemplateLimitAndSavesMemberCoupon() {
        Coupon activityCoupon = buildStartedCoupon(CouponGetEnum.ACTIVITY, 10, 2, 1);
        activityCoupon.setId("c-100");
        activityCoupon.setStoreId(PromotionTools.PLATFORM_ID);
        when(couponReceive.lockCoupon("c-100")).thenReturn(activityCoupon);
        when(memberCouponMapper.lockReceivedIds("c-100", "m-1")).thenReturn(List.of("mc-old"));

        service.receiveCoupon("c-100", "m-1", "张三");

        verify(couponReceive).receiveCoupon("c-100", 1);
        ArgumentCaptor<MemberCoupon> captor = ArgumentCaptor.forClass(MemberCoupon.class);
        verify(memberCouponMapper).insert(captor.capture());
        MemberCoupon saved = captor.getValue();
        assertEquals("m-1", saved.getMemberId());
        assertEquals("张三", saved.getMemberName());
        assertEquals(MemberCouponStatusEnum.NEW.name(), saved.getMemberCouponStatus());
        assertTrue(Boolean.TRUE.equals(saved.getPlatformFlag()));
    }

    /**
     * 构造处于进行中（START）状态的测试优惠券。
     *
     * @param getType     领取方式
     * @param publishNum  发行总量
     * @param receivedNum 已领取数量
     * @param limitNum    每人限领数量
     * @return 优惠券实体
     */
    private Coupon buildStartedCoupon(CouponGetEnum getType, int publishNum, int receivedNum, int limitNum) {
        Coupon coupon = new Coupon();
        coupon.setId("c-1");
        coupon.setGetType(getType.name());
        coupon.setPublishNum(publishNum);
        coupon.setReceivedNum(receivedNum);
        coupon.setCouponLimitNum(limitNum);
        coupon.setRangeDayType(CouponRangeDayEnum.FIXEDTIME.name());
        coupon.setStartTime(new Date(System.currentTimeMillis() - 3_600_000L));
        coupon.setEndTime(new Date(System.currentTimeMillis() + 3_600_000L));
        assertEquals(PromotionsStatusEnum.START.name(), coupon.getPromotionStatus());
        return coupon;
    }
}
