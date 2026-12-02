package cn.lili.trigger.delay.queue;

import cn.lili.cache.Cache;
import cn.lili.trigger.delay.AbstractDelayQueueMachineFactory;
import cn.lili.trigger.enums.DelayQueueEnums;
import org.springframework.stereotype.Component;

/**
 * 促销延迟队列
 *
 * @author paulG
 * @version v4.1
 * @since 2020/11/17 7:19 下午
 * @since 1
 */
@Component
public class PromotionDelayQueue extends AbstractDelayQueueMachineFactory {

    /**
     * 构造促销延迟队列。
     *
     * @param cache 缓存服务
     */
    public PromotionDelayQueue(Cache cache) {
        super(cache);
    }


    @Override
    public String setDelayQueueName() {
        return DelayQueueEnums.PROMOTION.name();
    }
}
