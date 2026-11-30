package cn.lili.timetask.handler.impl.member;

import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.ThreadPoolUtil;
import cn.lili.modules.member.classification.ClassificationAudienceService;
import cn.lili.modules.member.classification.ClassificationMetricService;
import cn.lili.modules.member.classification.ClassificationOperationService;
import lombok.RequiredArgsConstructor;
import org.redisson.api.RLock;
import org.redisson.api.RedissonClient;
import org.springframework.stereotype.Component;

import java.util.concurrent.atomic.AtomicBoolean;

/**
 * 平台客户分类调度入口，由 li_timed_task 注册；全局分布式锁避免多实例重复消费。
 * 明细与快照由业务事务防重，锁使用看门狗续期；重启后可继续未完成任务。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@Component("memberClassificationExecute")
@RequiredArgsConstructor
public class MemberClassificationExecute {

    private static final String WORKER_LOCK_KEY = "member:classification:worker";

    private final ClassificationMetricService metrics;
    private final ClassificationAudienceService audience;
    private final ClassificationOperationService operations;
    private final RedissonClient redisson;
    private final AtomicBoolean pending = new AtomicBoolean(false);

    /**
     * 写请求落库后立即异步触发消费，避免干等每分钟定时调度；并发触发合并补跑，定时任务继续兜底。
     */
    public void triggerAsync() {
        pending.set(true);
        ThreadPoolUtil.getPool().execute(() -> {
            while (pending.getAndSet(false)) {
                execute();
            }
        });
    }

    /**
     * 每分钟消费有限数量的交易指标、名单快照及批量运营请求。
     */
    public void execute() {
        RLock lock = redisson.getLock(WORKER_LOCK_KEY);
        if (!lock.tryLock()) {
            return;
        }
        try {
            metrics.drain();
            audience.drainSnapshots();
            operations.drain();
        } finally {
            if (lock.isHeldByCurrentThread()) {
                lock.unlock();
            }
        }
    }

    /**
     * 每日 00:10 先计算当日交易指标，指标成功后再排队刷新所有启用分群，避免使用昨日旧批次。
     */
    public void daily() {
        RLock lock = redisson.getLock(WORKER_LOCK_KEY);
        if (!lock.tryLock()) {
            return;
        }
        try {
            metrics.drain();
            String batchId = metrics.enqueue(true);
            metrics.drain();
            if (!metrics.isBatchSucceeded(batchId)) {
                throw new IllegalStateException("今日指标未成功，保留旧分群结果");
            }
            for (String segmentId : audience.listEnabledSegmentIds()) {
                try {
                    audience.refresh(segmentId, "SYSTEM");
                } catch (ServiceException e) {
                    audience.recordDependencyError(segmentId, ClassificationAudienceService.message(e));
                }
            }
        } finally {
            if (lock.isHeldByCurrentThread()) {
                lock.unlock();
            }
        }
    }
}
