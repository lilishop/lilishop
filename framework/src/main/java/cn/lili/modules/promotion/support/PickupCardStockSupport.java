package cn.lili.modules.promotion.support;

import cn.lili.cache.Cache;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.goods.support.GoodsStockAggregateSupport;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import lombok.RequiredArgsConstructor;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.stereotype.Component;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;

import java.util.Comparator;
import java.util.List;

/**
 * 提货卡库存扣减与取消归还支撑组件。
 * 与普通购买共用 Redis 库存键及原子脚本，数据库事务回滚时通过事务同步回调执行逆向库存补偿并清理商品缓存。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Component
@RequiredArgsConstructor
public class PickupCardStockSupport {

    /** 商品规格服务 */
    private final GoodsSkuService goodsSkuService;

    /** 缓存服务 */
    private final Cache<Object> cache;

    /** 商品库存汇总支撑组件 */
    private final GoodsStockAggregateSupport stockAggregates;

    /** Redis 字符串模板 */
    private final StringRedisTemplate redis;

    /** 库存原子扣减/归还 Lua 脚本 */
    private final DefaultRedisScript<Boolean> quantityScript;

    /**
     * 预扣提货卡交易中的商品库存：先原子扣减 Redis，再按 SKU 主键顺序扣减数据库库存并同步汇总。
     * 数据库事务回滚时自动补偿 Redis 库存，无论提交或回滚均清理商品信息缓存。
     *
     * @param trade 已完成商品校验的提货交易
     */
    public void reserveStock(TradeDTO trade) {
        List<String> keys = trade.getSkuList().stream()
                .map(item -> GoodsSkuService.getStockCacheKey(item.getGoodsSku().getId())).toList();
        Object[] amounts = keys.stream().map(key -> "-1").toArray();
        if (!Boolean.TRUE.equals(redis.execute(quantityScript, keys, amounts))) {
            throw error("商品库存不足，请重新选择");
        }
        TransactionSynchronizationManager.registerSynchronization(new StockSynchronization(
                () -> compensateStock(keys, keys.stream().map(key -> "1").toArray()),
                () -> trade.getSkuList().forEach(item -> cache.remove(GoodsSkuService.getCacheKeys(item.getGoodsSku().getId())))));
        // 固定顺序执行数据库条件扣减，不把读到的 Redis 旧值覆盖回库存缓存，也不改动促销库存。
        List<GoodsSku> skus = trade.getSkuList().stream()
                .map(CartSkuVO::getGoodsSku)
                .sorted(Comparator.comparing(GoodsSku::getId))
                .toList();
        for (GoodsSku sku : skus) {
            if (!goodsSkuService.reduceQuantityDirectly(sku.getId(), 1)) {
                throw error("商品库存已变更，请刷新后重试");
            }
        }
        skus.stream().map(GoodsSku::getGoodsId).distinct().sorted().forEach(stockAggregates::updateStock);
    }

    /**
     * 提货订单取消后恢复商品库存：先原子归还 Redis 库存，再按 SKU 主键顺序增加数据库库存并刷新汇总。
     * 数据库事务回滚时自动扣回已归还的 Redis 库存。
     *
     * @param orderItems 已取消提货订单的商品项列表
     */
    public void releaseStock(List<OrderItem> orderItems) {
        List<OrderItem> items = orderItems.stream()
                .sorted(Comparator.comparing(OrderItem::getSkuId)).toList();
        List<String> keys = items.stream().map(i -> GoodsSkuService.getStockCacheKey(i.getSkuId())).toList();
        items.forEach(i -> goodsSkuService.getStock(i.getSkuId()));
        if (!Boolean.TRUE.equals(redis.execute(quantityScript, keys, items.stream().map(i -> String.valueOf(i.getNum())).toArray()))) {
            throw error("恢复商品库存失败，请重试");
        }
        TransactionSynchronizationManager.registerSynchronization(new StockSynchronization(
                () -> compensateStock(keys, items.stream().map(i -> String.valueOf(-i.getNum())).toArray()),
                () -> items.forEach(i -> cache.remove(GoodsSkuService.getCacheKeys(i.getSkuId())))));
        for (OrderItem item : items) {
            if (!goodsSkuService.increaseQuantityDirectly(item.getSkuId(), item.getNum())) {
                throw error("恢复商品库存失败，请重试");
            }
        }
        items.stream().map(OrderItem::getGoodsId).distinct().sorted().forEach(stockAggregates::updateStock);
    }

    /**
     * 数据库回滚时按本事务的反向数量补偿 Redis，失败抛异常供事务同步日志定位。
     *
     * @param keys       Redis 库存键列表
     * @param quantities 反向补偿数量数组
     */
    private void compensateStock(List<String> keys, Object[] quantities) {
        if (!Boolean.TRUE.equals(redis.execute(quantityScript, keys, quantities))) {
            throw new IllegalStateException("提货卡库存事务补偿失败，需要核对库存，SKU 数量=" + keys.size());
        }
    }

    /**
     * 将规则错误转换为业务异常，保持现有 API 错误响应格式。
     *
     * @param message 错误提示
     * @return 业务异常
     */
    private static ServiceException error(String message) {
        return new ServiceException(ResultCode.PARAMS_ERROR, message);
    }

    /**
     * 库存事务完成回调；仅回滚时执行逆向库存变更，任何结果都清理商品信息缓存。
     * 此回调处理可正常返回的事务失败；跨进程故障恢复仍需结合库存对账。
     *
     * @author Bulbasaur
     * @since 2026-12-02
     */
    private static final class StockSynchronization implements TransactionSynchronization {

        /** 数据库事务未提交时执行的库存补偿，不涉及提货卡权益 */
        private final Runnable rollback;

        /** 无论提交还是回滚，均删除可能过时的 SKU 信息缓存 */
        private final Runnable clearCache;

        /**
         * 构造库存事务同步回调。
         *
         * @param rollback   事务回滚补偿动作
         * @param clearCache 缓存清理动作
         */
        private StockSynchronization(Runnable rollback, Runnable clearCache) {
            this.rollback = rollback;
            this.clearCache = clearCache;
        }

        @Override
        public void afterCompletion(int status) {
            try {
                if (status != STATUS_COMMITTED) {
                    rollback.run();
                }
            } finally {
                clearCache.run();
            }
        }
    }
}
