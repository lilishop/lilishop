package cn.lili.timetask.handler.impl.promotion;

import cn.lili.modules.promotion.support.LotteryClaimMaintenance;
import cn.lili.timetask.handler.EveryMinuteExecute;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

/**
 * 由li_timed_task独立注册的每分钟领奖维护任务，过期释放库存并重试待领奖站内信。
 * 保留每分钟接口支持旧批量入口，重复触发由领奖行锁及状态保护。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
@Component
@RequiredArgsConstructor
public class LotteryClaimMinuteExecute implements EveryMinuteExecute {

    /** 抽奖领奖维护组件 */
    private final LotteryClaimMaintenance maintenance;

    /**
     * 执行有界维护批次，失败隔离及独立事务由维护组件负责。
     */
    @Override
    public void execute() { maintenance.execute(); }
}
