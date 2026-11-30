package cn.lili.modules.member.classification;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.mapper.MemberCouponMapper;
import cn.lili.modules.promotion.serviceimpl.MemberCouponServiceImpl;
import cn.lili.modules.promotion.support.CouponReceiveSupport;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 运营与原领取链路共用券当前锁及限领规则的回归测试，不连接数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
class ClassificationCouponLimitTest {

    /** 普通券达到限领数时拒绝，按当前锁定记录读取而不是旧快照计数。 */
    @Test
    void currentReceivedRecordsEnforceLimit() {
        CouponReceiveSupport support = mock(CouponReceiveSupport.class);
        MemberCouponMapper mapper = mock(MemberCouponMapper.class);
        Coupon coupon = mock(Coupon.class);
        when(support.lockCoupon("coupon")).thenReturn(coupon);
        when(coupon.getPromotionStatus()).thenReturn("START");
        when(coupon.getPublishNum()).thenReturn(0);
        when(coupon.getGetType()).thenReturn("FREE");
        when(coupon.getCouponLimitNum()).thenReturn(1);
        when(mapper.lockReceivedIds("coupon", "member")).thenReturn(List.of("received"));

        MemberCouponServiceImpl service = new MemberCouponServiceImpl();
        ReflectionTestUtils.setField(service, "couponReceive", support);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);

        assertThrows(ServiceException.class, () -> service.checkCouponLimit("coupon", "member"));
        verify(support).lockCoupon("coupon");
        verify(mapper).lockReceivedIds("coupon", "member");
    }

    /** 活动券继续沿用活动规则，不因本次运营建设改变既有模板限领口径。 */
    @Test
    void activityCouponKeepsExistingExemption() {
        CouponReceiveSupport support = mock(CouponReceiveSupport.class);
        MemberCouponMapper mapper = mock(MemberCouponMapper.class);
        Coupon coupon = mock(Coupon.class);
        when(support.lockCoupon("coupon")).thenReturn(coupon);
        when(coupon.getPromotionStatus()).thenReturn("START");
        when(coupon.getPublishNum()).thenReturn(0);
        when(coupon.getGetType()).thenReturn("ACTIVITY");
        when(coupon.getCouponLimitNum()).thenReturn(1);
        when(mapper.lockReceivedIds("coupon", "member")).thenReturn(List.of("received"));

        MemberCouponServiceImpl service = new MemberCouponServiceImpl();
        ReflectionTestUtils.setField(service, "couponReceive", support);
        ReflectionTestUtils.setField(service, "baseMapper", mapper);

        assertDoesNotThrow(() -> service.checkCouponLimit("coupon", "member"));
    }
}
