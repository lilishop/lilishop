package cn.lili.timetask.dynamic;

import cn.lili.modules.promotion.support.LotteryClaimMaintenance;
import cn.lili.modules.system.entity.dos.TimedTask;
import cn.lili.modules.system.service.TimedTaskService;
import cn.lili.timetask.handler.impl.promotion.LotteryClaimMinuteExecute;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.redisson.api.RBucket;
import org.redisson.api.RLock;
import org.redisson.api.RTopic;
import org.redisson.api.RedissonClient;
import org.redisson.client.codec.StringCodec;
import org.springframework.context.ApplicationContext;
import org.springframework.scheduling.concurrent.ThreadPoolTaskScheduler;
import org.springframework.scheduling.support.CronTrigger;

import java.time.Duration;
import java.util.List;
import java.util.concurrent.ScheduledFuture;

import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 验证领奖维护由数据库驱动的独立调度加载，不依赖默认关闭的旧批量调度。
 * 模拟任务配置、Redisson 分布式锁及线程池，不连接数据库、不启动真实定时器。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class LotteryClaimSchedulingTest {
    /**
     * 启用的领奖任务成功挂载，回调通过真实Bean触发库存与通知维护。
     */
    @Test
    @SuppressWarnings("unchecked")
    void registeredClaimTaskRunsThroughDynamicScheduler() {
        TimedTaskService tasks = mock(TimedTaskService.class);
        ThreadPoolTaskScheduler scheduler = mock(ThreadPoolTaskScheduler.class);
        ApplicationContext context = mock(ApplicationContext.class);
        RedissonClient redisson = mock(RedissonClient.class);
        RLock lock = mock(RLock.class);
        RBucket<String> bucket = mock(RBucket.class);
        RTopic topic = mock(RTopic.class);
        when(redisson.getLock(anyString())).thenReturn(lock);
        when(lock.tryLock()).thenReturn(true);
        when(lock.isHeldByCurrentThread()).thenReturn(true);
        doReturn(bucket).when(redisson).getBucket(anyString(), eq(StringCodec.INSTANCE));
        when(bucket.setIfAbsent(anyString(), any(Duration.class))).thenReturn(true);
        when(redisson.getTopic(anyString(), eq(StringCodec.INSTANCE))).thenReturn(topic);
        when(topic.addListener(eq(String.class), any())).thenReturn(1);

        LotteryClaimMaintenance maintenance = mock(LotteryClaimMaintenance.class);
        LotteryClaimMinuteExecute handler = new LotteryClaimMinuteExecute(maintenance);
        TimedTask task = TimedTask.builder().id("LotteryClaimMinuteExecute").taskName("抽奖商品领奖维护")
                .beanName("lotteryClaimMinuteExecute").methodName("execute").cron("0 * * * * ?").status(true).build();
        when(tasks.list()).thenReturn(List.of(task)); when(tasks.getById(task.getId())).thenReturn(task);
        when(context.containsBean(task.getBeanName())).thenReturn(true); when(context.getBean(task.getBeanName())).thenReturn(handler);
        doReturn(mock(ScheduledFuture.class)).when(scheduler).schedule(any(Runnable.class), any(CronTrigger.class));
        DynamicTaskManager manager = new DynamicTaskManager(scheduler, tasks, context, redisson, new DynamicTaskProperties());
        manager.init();
        ArgumentCaptor<Runnable> callback = ArgumentCaptor.forClass(Runnable.class);
        verify(scheduler).schedule(callback.capture(), any(CronTrigger.class)); verifyNoInteractions(maintenance);
        callback.getValue().run();
        verify(maintenance).execute(); verify(tasks).updateById(any(TimedTask.class));
        verify(lock).unlock();
    }
}
