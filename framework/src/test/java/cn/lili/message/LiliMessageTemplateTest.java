package cn.lili.message;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.data.redis.connection.stream.RecordId;
import org.springframework.data.redis.core.RedisCallback;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ZSetOperations;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;

import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyDouble;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * {@link LiliMessageTemplate} 单元测试，验证瞬时退避重试、有界本地补偿队列、补发恢复与事务提交后发送。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
class LiliMessageTemplateTest {

    @AfterEach
    void tearDown() {
        if (TransactionSynchronizationManager.isSynchronizationActive()) {
            TransactionSynchronizationManager.clearSynchronization();
        }
        TransactionSynchronizationManager.setActualTransactionActive(false);
    }

    /**
     * 回归防线：确保 LiliMessageTemplate 仅声明唯一构造器，在无 @Autowired 注解时可被 Spring 容器正常实例化。
     */
    @Test
    @DisplayName("LiliMessageTemplate 仅声明单构造器且可被 Spring 容器自动装配")
    void springContainerInstantiatesSingleConstructorBeanWithoutAutowired() {
        assertEquals(1, LiliMessageTemplate.class.getDeclaredConstructors().length);
        try (AnnotationConfigApplicationContext ctx = new AnnotationConfigApplicationContext()) {
            ctx.registerBean(StringRedisTemplate.class, () -> mock(StringRedisTemplate.class));
            ctx.register(LiliMessageTemplate.class);
            ctx.refresh();
            assertNotNull(ctx.getBean(LiliMessageTemplate.class));
        }
    }

    /**
     * 验证 Redis 瞬时抖动在重试窗口内恢复时，消息成功写入且不进入补偿队列，同时触发成功回调。
     */
    @Test
    @DisplayName("Redis 瞬时抖动经短退避重试后成功发送")
    void retriesTransientRedisErrorAndSucceeds() {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        when(redis.execute(any(RedisCallback.class)))
                .thenThrow(new RuntimeException("redis blip"))
                .thenReturn(RecordId.of("1700000000000-0"));

        LiliMessageTemplate template = LiliMessageTemplate.forTest(redis, new long[]{0L, 0L}, 10, false);
        MessageSendCallback callback = mock(MessageSendCallback.class);

        template.asyncSend("lili_order_topic:PAY", "{\"orderSn\":\"O1\"}", callback);

        verify(redis, times(2)).execute(any(RedisCallback.class));
        verify(callback).onSuccess(any(SendResult.class));
        verify(callback, never()).onException(any());
        assertEquals(0, template.getPendingCompensationCount());
        assertEquals(0L, template.getDroppedCompensationCount());
    }

    /**
     * 验证 Redis 持续故障时触发失败回调并进入本地补偿队列；Redis 恢复后 flushCompensationQueue 自动补发清空。
     */
    @Test
    @DisplayName("重试耗尽转入本地补偿队列并在 Redis 恢复后自动补发")
    void enqueuesCompensationOnPersistentFailureAndFlushesOnRecovery() {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        AtomicInteger calls = new AtomicInteger(0);
        when(redis.execute(any(RedisCallback.class))).thenAnswer(inv -> {
            if (calls.incrementAndGet() <= 4) {
                throw new RuntimeException("redis down");
            }
            return RecordId.of("1700000000001-0");
        });

        LiliMessageTemplate template = LiliMessageTemplate.forTest(redis, new long[]{0L, 0L}, 10, false);
        MessageSendCallback callback = mock(MessageSendCallback.class);

        template.asyncSend("lili_order_topic:PAY", "{\"orderSn\":\"O2\"}", callback);
        // 1 + 2 = 3 次均失败，触发 onException 并进入本地补偿队列
        verify(redis, times(3)).execute(any(RedisCallback.class));
        verify(callback).onException(any(Throwable.class));
        assertEquals(1, template.getPendingCompensationCount());

        // 第 4 次（首次补发）仍失败：放回队头不丢失
        assertEquals(0, template.flushCompensationQueue());
        assertEquals(1, template.getPendingCompensationCount());

        // 第 5 次 Redis 恢复：补发成功并清空待补偿计数
        assertEquals(1, template.flushCompensationQueue());
        assertEquals(0, template.getPendingCompensationCount());
    }

    /**
     * 验证延时消息写入 ZSet 失败后同样进入本地补偿队列，并在恢复后重新写入延时 ZSet。
     */
    @Test
    @DisplayName("延时消息发送失败后支持本地补偿写回 ZSet")
    @SuppressWarnings("unchecked")
    void delayedMessageEnqueuesAndFlushesToDelayZSet() {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        ZSetOperations<String, String> zSetOps = mock(ZSetOperations.class);
        when(redis.opsForZSet()).thenReturn(zSetOps);
        when(zSetOps.add(eq(LiliMessageTemplate.DELAY_KEY), any(), anyDouble()))
                .thenThrow(new RuntimeException("redis down"))
                .thenReturn(true);

        LiliMessageTemplate template = LiliMessageTemplate.forTest(redis, new long[0], 10, false);
        SendResult result = template.syncSend("lili_promotion_topic:START", "promo-1", 3000, 2);

        assertNotNull(result);
        assertEquals(1, template.getPendingCompensationCount());
        assertEquals(1, template.flushCompensationQueue());
        assertEquals(0, template.getPendingCompensationCount());
        verify(zSetOps, times(2)).add(eq(LiliMessageTemplate.DELAY_KEY), any(), anyDouble());
    }

    /**
     * 验证本地补偿队列具备严格容量上限，超限丢弃并累加 droppedCompensationCount 防止 OOM。
     */
    @Test
    @DisplayName("本地补偿队列满载时按容量上限拦截并记录丢弃数")
    void enforcesBoundedCompensationCapacity() {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        when(redis.execute(any(RedisCallback.class))).thenThrow(new RuntimeException("redis down"));

        LiliMessageTemplate template = LiliMessageTemplate.forTest(redis, new long[0], 2, false);
        template.sendOneWay("lili_order_topic:A", "1");
        template.sendOneWay("lili_order_topic:B", "2");
        template.sendOneWay("lili_order_topic:C", "3");

        assertEquals(2, template.getPendingCompensationCount());
        assertEquals(1L, template.getDroppedCompensationCount());
    }

    /**
     * 验证处于 Spring 活跃事务中时延迟至 afterCommit 才发送，未提交前不会写入 Redis。
     */
    @Test
    @DisplayName("事务活跃期间延迟至 afterCommit 后写入 Redis")
    void defersPublishUntilTransactionAfterCommit() {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        when(redis.execute(any(RedisCallback.class))).thenReturn(RecordId.of("1700000000002-0"));

        TransactionSynchronizationManager.initSynchronization();
        TransactionSynchronizationManager.setActualTransactionActive(true);

        LiliMessageTemplate template = LiliMessageTemplate.forTest(redis, new long[0], 10, false);
        template.syncSend("lili_order_topic:CREATE", "ORD-TX");

        verify(redis, never()).execute(any(RedisCallback.class));
        for (TransactionSynchronization sync : TransactionSynchronizationManager.getSynchronizations()) {
            sync.afterCommit();
        }
        verify(redis, times(1)).execute(any(RedisCallback.class));
    }
}
