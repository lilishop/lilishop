package cn.lili.timetask.handler.impl.coupon;

import cn.lili.modules.member.service.MemberBenefitService;
import cn.lili.timetask.handler.EveryHourExecute;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

/**
 * 客户权益小时任务入口，委托权益服务执行当前周期发放及失败恢复，发放账本负责来源和周期防重。
 *
 * @author Bulbasaur
 * @since 2026-11-04
 */
@Component
@RequiredArgsConstructor
public class MemberBenefitExecute implements EveryHourExecute {

    /** 会员权益服务 */
    private final MemberBenefitService memberBenefitService;

    /**
     * 调用权益服务扫描普通等级及有效付费会员订单，处理当前周期权益并恢复符合条件的待发放或失败记录。
     */
    @Override
    public void execute() {
        memberBenefitService.processScheduledBenefits();
    }
}
