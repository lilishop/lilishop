package cn.lili.trigger.listen;

import cn.hutool.json.JSONUtil;
import cn.lili.cache.Cache;
import cn.lili.trigger.AbstractDelayQueueListen;
import cn.lili.trigger.enums.DelayQueueEnums;
import cn.lili.trigger.interfaces.TimeTrigger;
import cn.lili.trigger.model.TimeTriggerMsg;
import org.springframework.boot.ApplicationArguments;
import org.springframework.stereotype.Component;

/**
 * PromotionTimeTriggerListen
 *
 * @author Chopper
 * @version v1.0
 * 2021-06-11 10:47
 */
@Component
public class PromotionDelayQueueListen extends AbstractDelayQueueListen {

    /** 延时任务触发器 */
    private final TimeTrigger timeTrigger;

    /**
     * 构造促销延时队列监听器。
     *
     * @param cache       缓存服务
     * @param timeTrigger 延时任务触发器
     */
    public PromotionDelayQueueListen(Cache cache, TimeTrigger timeTrigger) {
        super(cache);
        this.timeTrigger = timeTrigger;
    }

    @Override
    public void invoke(String jobId) {
        timeTrigger.execute(JSONUtil.toBean(jobId, TimeTriggerMsg.class));
    }


    @Override
    public String setDelayQueueName() {
        return DelayQueueEnums.PROMOTION.name();
    }

    @Override
    public void run(ApplicationArguments args) throws Exception {
        this.init();
    }
}
