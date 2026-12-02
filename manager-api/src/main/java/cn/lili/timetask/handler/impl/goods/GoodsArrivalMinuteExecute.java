package cn.lili.timetask.handler.impl.goods;

import cn.lili.modules.goods.service.GoodsArrivalNoticeService;
import cn.lili.timetask.handler.EveryMinuteExecute;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

/**
 * 每分钟展开主动补货事件和执行到货通知补偿，由li_timed_task注册，重复调度由数据库锁防重。
 * @author Bulbasaur
 * @since 2026-11-22
 */
@Component
@RequiredArgsConstructor
public class GoodsArrivalMinuteExecute implements EveryMinuteExecute {

    /** 商品到货提醒服务 */
    private final GoodsArrivalNoticeService service;

    /** 执行有界批次，通知失败不影响库存事务。 */
    @Override
    public void execute() {
        service.execute();
    }
}
