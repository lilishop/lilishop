package cn.lili.modules.promotion.serviceimpl;

import java.math.BigDecimal;
import cn.lili.cache.Cache;
import cn.lili.modules.store.mapper.StoreMapper;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.goods.support.GoodsStockAggregateSupport;
import cn.lili.modules.promotion.support.LotteryGoodsSupport;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.ValueOperations;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 商品奖库存边界测试，验证销售资格、库存不足、事务回滚补偿及提交不补偿。
 * 模拟Redis脚本和事务同步，不代替真实MySQL并发或Redis故障集成验证。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class LotteryGoodsSupportTest {
    private final StoreMapper stores = mock(StoreMapper.class);
    private final GoodsSkuMapper skus = mock(GoodsSkuMapper.class);
    private final GoodsStockAggregateSupport aggregates = mock(GoodsStockAggregateSupport.class);
    private final StringRedisTemplate redis = mock(StringRedisTemplate.class);
    private final DefaultRedisScript<Boolean> script = new DefaultRedisScript<>();
    private final Cache cache = mock(Cache.class);
    private final ApplicationEventPublisher events = mock(ApplicationEventPublisher.class);
    private final LotteryGoodsSupport support = new LotteryGoodsSupport();
    private GoodsSku sku;

    /**
     * 初始化营业店铺的可售实物及模拟事务同步。
     */
    @BeforeEach
    @SuppressWarnings("unchecked")
    void setup() {
        ReflectionTestUtils.setField(support, "skus", skus); ReflectionTestUtils.setField(support, "aggregates", aggregates);
        ReflectionTestUtils.setField(support, "redis", redis); ReflectionTestUtils.setField(support, "quantityScript", script);
        ReflectionTestUtils.setField(support, "cache", cache); ReflectionTestUtils.setField(support, "events", events);
        sku = new GoodsSku(); sku.setId("sku"); sku.setGoodsId("goods"); sku.setSelfOperated(true); sku.setGoodsType("PHYSICAL_GOODS");
        ReflectionTestUtils.setField(support, "stores", stores);
        Store store = new Store(); store.setStoreDisable("OPEN"); store.setStoreName("商家店铺");
        when(stores.selectById("store")).thenReturn(store);
        sku.setStoreId("store"); sku.setPrice(new BigDecimal("18.20"));
        sku.setMarketEnable("UPPER"); sku.setAuthFlag("PASS"); sku.setQuantity(2);
        when(skus.lockLotterySku("sku")).thenReturn(sku);
        when(redis.opsForValue()).thenReturn(mock(ValueOperations.class));
        when(redis.execute(eq(script), anyList(), anyString())).thenReturn(true);
        when(skus.reduceStock("sku", 1)).thenReturn(1); when(skus.increaseStock("sku", 1)).thenReturn(1);
        TransactionSynchronizationManager.initSynchronization();
    }

    /**
     * 清理线程同步上下文，避免污染后续测试。
     */
    @AfterEach
    void clear() { TransactionSynchronizationManager.clearSynchronization(); }

    /**
     * 所有营业店铺可售实物均可参与，虚拟商品除外。
     */
    @Test
    void allStoresPhysicalSkuIsEligible() {
        assertThat(support.checkSku("sku")).isSameAs(sku);
        sku.setSelfOperated(false); assertThat(support.checkSku("sku")).isSameAs(sku);
        assertThat(sku.getStoreName()).isEqualTo("商家店铺");
        sku.setSelfOperated(true); sku.setGoodsType("VIRTUAL_GOODS"); assertThat(support.reserve("sku", "record")).isNull();
        verify(skus, never()).reduceStock(anyString(), anyInt());
    }

    /**
     * 关闭店铺和不可结算金额均不能扣库存。
     */
    @Test
    void closedStoreAndInvalidPricesAreRejected() {
        for (BigDecimal price : new BigDecimal[]{null, BigDecimal.ZERO, new BigDecimal("-1"), new BigDecimal("1.001"), new BigDecimal("100000000")}) {
            sku.setPrice(price); assertThat(support.reserve("sku", "record")).isNull();
        }
        sku.setPrice(new BigDecimal("18.20")); when(stores.selectById("store")).thenReturn(null);
        assertThat(support.reserve("sku", "record")).isNull();
        verify(skus, never()).reduceStock(anyString(), anyInt());
    }

    /**
     * Redis无可售库存时不扣数据库，不产生成功预留事件。
     */
    @Test
    void redisShortageDoesNotDebitDatabase() {
        when(redis.execute(eq(script), anyList(), eq("-1"))).thenReturn(false);
        assertThat(support.reserve("sku", "record")).isNull();
        verify(skus, never()).reduceStock(anyString(), anyInt()); verifyNoInteractions(events);
    }

    /**
     * 预留事务回滚需要还回Redis，提交不反向变更，最终都清详情缓存。
     */
    @Test
    void reservationRollbackCompensatesRedis() {
        support.reserve("sku", "record");
        TransactionSynchronizationManager.getSynchronizations().forEach(s -> s.afterCompletion(TransactionSynchronization.STATUS_ROLLED_BACK));
        verify(redis).execute(eq(script), anyList(), eq("1")); verify(cache).remove(anyString());
    }

    /**
     * 成功提交不再增加库存，避免中奖后库存被错误还原。
     */
    @Test
    void committedReservationDoesNotCompensate() {
        support.reserve("sku", "record");
        TransactionSynchronizationManager.getSynchronizations().forEach(s -> s.afterCompletion(TransactionSynchronization.STATUS_COMMITTED));
        verify(redis, never()).execute(eq(script), anyList(), eq("1")); verify(cache).remove(anyString());
    }

    /**
     * 数据库扣减失败必须抛错以触发外层回滚，不能吞为已成功中奖。
     */
    @Test
    void databaseShortageAbortsReservation() {
        when(skus.reduceStock("sku", 1)).thenReturn(0);
        assertThatThrownBy(() -> support.reserve("sku", "record")).hasMessageContaining("原请求号"); verifyNoInteractions(events);
    }

    /**
     * 删除的规格仍可释放，释放事务回滚时反向扣回Redis，不能触发主动补货信号。
     */
    @Test
    void deletedSkuCanReleaseAndRollbackRelease() {
        sku.setDeleteFlag(true); support.release("sku", "record");
        TransactionSynchronizationManager.getSynchronizations().forEach(s -> s.afterCompletion(TransactionSynchronization.STATUS_ROLLED_BACK));
        verify(skus).increaseStock("sku", 1); verify(redis).execute(eq(script), anyList(), eq("-1"));
        verify(events).publishEvent(any(cn.lili.modules.stock.event.StockFlowEvent.class));
    }
}
