package cn.lili.trigger.executor;

import cn.hutool.json.JSONUtil;
import cn.lili.modules.promotion.service.CouponActivityService;
import cn.lili.trigger.TimeTriggerExecutor;
import cn.lili.trigger.message.CouponActivityMessage;
import cn.lili.trigger.model.TimeExecuteConstant;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

/**
 * 优惠券活动精准发圈延时触发
 *
 * @author Bulbasaur
 * @since 2021/6/1 5:02 下午
 */
@Slf4j
@Component(TimeExecuteConstant.COUPON_ACTIVITY_EXECUTOR)
@RequiredArgsConstructor
public class CouponActivityTriggerExecutor implements TimeTriggerExecutor {

    /** 优惠券活动服务 */
    private final CouponActivityService couponActivityService;

    @Override
    public void execute(Object object) {
        CouponActivityMessage couponActivityMessage = JSONUtil.toBean(JSONUtil.parseObj(object), CouponActivityMessage.class);
        couponActivityService.specifyCoupon(couponActivityMessage.getCouponActivityId());
    }
}
