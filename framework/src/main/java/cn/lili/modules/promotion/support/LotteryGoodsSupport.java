package cn.lili.modules.promotion.support;

import cn.lili.cache.Cache;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.goods.support.GoodsStockAggregateSupport;
import cn.lili.modules.stock.entity.dto.StockFlowMessage;
import cn.lili.modules.stock.event.StockFlowEvent;
import lombok.RequiredArgsConstructor;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.stereotype.Component;
import org.springframework.transaction.annotation.Propagation;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;
import java.util.List;
import java.math.BigDecimal;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.mapper.StoreMapper;

/**
 * 商品奖品校验与库存预留，复用现有库存脚本、SPU汇总及库存台账事件。
 * 中奖从可售库存扣一件，领奖和发货不重复扣减；过期只还商品，不恢复奖池累计名额。
 * 数据库回滚时反向补偿Redis，跨资源进程故障仍需库存对账；过期归还不触发主动补货到货提醒。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
@Component
@RequiredArgsConstructor
public class LotteryGoodsSupport {
    /** 商品规格持久层 */
    private final GoodsSkuMapper skus;
    /** 店铺持久层 */
    private final StoreMapper stores;
    /** 商品库存汇总支撑组件 */
    private final GoodsStockAggregateSupport aggregates;
    /** Redis 字符串模板 */
    private final StringRedisTemplate redis;
    /** 库存原子扣减/归还 Lua 脚本 */
    private final DefaultRedisScript<Boolean> quantityScript;
    /** 缓存服务 */
    private final Cache cache;
    /** 应用事件发布器 */
    private final ApplicationEventPublisher events;

    /**
     * 配置时校验全平台普通实物规格，不预扣奖池总库存。
     *
     * @param id 商品规格ID
     * @return 有效的商品规格
     */
    @Transactional(propagation = Propagation.MANDATORY)
    public GoodsSku checkSku(String id) {
        GoodsSku sku = skus.lockLotterySku(id);
        if (!eligible(sku)) throw error("请选择已上架、审核通过且有库存的实物商品规格");
        return sku;
    }

    /**
     * 中奖事务预留一件，资格失效或库存不足返回null并按谢谢参与处理，系统异常回滚。
     *
     * @param id 商品规格ID
     * @param recordId 本次抽奖记录ID
     * @return 已预留规格，无可用商品时为null
     */
    @Transactional(propagation = Propagation.MANDATORY)
    public GoodsSku reserve(String id, String recordId) {
        GoodsSku sku = skus.lockLotterySku(id);
        if (!eligible(sku) || !changeRedis(sku, -1)) return null;
        if (skus.reduceStock(id, 1) != 1) throw error("商品库存已变化，请使用原请求号重试");
        aggregates.updateStock(sku.getGoodsId());
        publishStock(sku, recordId, -1);
        return sku;
    }

    /**
     * 过期事务归还一件，包含逻辑删除规格，避免下架或删除后无法释放。
     *
     * @param id 商品规格ID
     * @param recordId 领奖记录ID
     */
    @Transactional(propagation = Propagation.MANDATORY)
    public void release(String id, String recordId) {
        GoodsSku sku = skus.lockLotterySku(id);
        if (sku == null || sku.getQuantity() == null || sku.getQuantity() >= Integer.MAX_VALUE) throw error("奖品库存无法恢复，请联系管理员");
        if (!changeRedis(sku, 1) || skus.increaseStock(id, 1) != 1) throw error("释放奖品库存失败");
        aggregates.updateStock(sku.getGoodsId());
        publishStock(sku, recordId, 1);
    }

    /**
     * 仅接受可销售的全平台普通实物商品规格。
     *
     * @param sku 已锁定的商品规格
     * @return 是否符合商品奖资格
     */
    private boolean eligible(GoodsSku sku) {
        return sku != null && !Boolean.TRUE.equals(sku.getDeleteFlag())
                && "PHYSICAL_GOODS".equals(sku.getGoodsType()) && "UPPER".equals(sku.getMarketEnable())
                && "PASS".equals(sku.getAuthFlag()) && sku.getQuantity() != null && sku.getQuantity() > 0 && validPrice(sku.getPrice()) && openStore(sku);
    }

    /**
     * 校验可结算的售卖价，单位元，最多两位小数；不将非法价格截断或按成本价代替。
     *
     * @param price SKU当前售卖价，单位元
     * @return 是否为大于0且不超过99999999元的两位小数金额
     */
    private boolean validPrice(BigDecimal price) {
        return price != null && price.compareTo(BigDecimal.ZERO) > 0 && price.compareTo(new BigDecimal("99999999")) <= 0
                && price.stripTrailingZeros().scale() <= 2;
    }

    /**
     * 仅开放店铺商品可中奖，店铺名从当前店铺记录取得，随后保存到中奖快照。
     *
     * @param sku 已锁定商品规格
     * @return 所属店铺是否仍在营业
     */
    private boolean openStore(GoodsSku sku) {
        Store store = stores.selectById(sku.getStoreId());
        if (store == null || Boolean.TRUE.equals(store.getDeleteFlag()) || !"OPEN".equals(store.getStoreDisable())) return false;
        sku.setStoreName(store.getStoreName());
        return true;
    }

    /**
     * 行锁内初始化缺失库存缓存，脚本成功后注册事务回滚补偿，提交和回滚均清理规格详情。
     *
     * @param sku 已锁定的规格快照
     * @param delta 库存件数，预留为-1、归还为1
     * @return 缓存库存变更是否成功
     */
    private boolean changeRedis(GoodsSku sku, int delta) {
        if (!TransactionSynchronizationManager.isSynchronizationActive()) throw new IllegalStateException("奖品库存必须在事务内变更");
        String key = GoodsSkuService.getStockCacheKey(sku.getId());
        redis.opsForValue().setIfAbsent(key, String.valueOf(sku.getQuantity()));
        if (!Boolean.TRUE.equals(redis.execute(quantityScript, List.of(key), String.valueOf(delta)))) return false;
        TransactionSynchronizationManager.registerSynchronization(new TransactionSynchronization() {
            /**
             * 数据库回滚时反向补偿，任何最终状态均清理规格详情缓存。
             *
             * @param status 数据库事务最终状态
             */
            @Override
            public void afterCompletion(int status) {
                try {
                    if (status != STATUS_COMMITTED && !Boolean.TRUE.equals(redis.execute(quantityScript, List.of(key), String.valueOf(-delta)))) {
                        throw new IllegalStateException("抽奖商品库存补偿失败，SKU=" + sku.getId());
                    }
                } finally {
                    cache.remove(GoodsSkuService.getCacheKeys(sku.getId()));
                }
            }
        });
        return true;
    }

    /**
     * 沿用事务提交后的库存台账，不计为商品销售或主动补货。
     *
     * @param sku 变更前规格快照
     * @param recordId 抽奖或领奖记录ID
     * @param delta 库存件数，预留为-1、归还为1
     */
    private void publishStock(GoodsSku sku, String recordId, int delta) {
        StockFlowMessage message = StockFlowMessage.builder().storeId(sku.getStoreId()).goodsId(sku.getGoodsId()).skuId(sku.getId())
                .goodsName(sku.getGoodsName()).specs(sku.getSpecs()).flowType(delta < 0 ? "LOTTERY_RESERVE" : "LOTTERY_EXPIRE")
                .direction(delta < 0 ? "OUT" : "IN").quantity(1).beforeStock(sku.getQuantity()).afterStock(sku.getQuantity() + delta)
                .bizSn(recordId).operator("SYSTEM").remark(delta < 0 ? "抽奖中奖预留一件" : "14天未提交领奖地址，归还一件").build();
        events.publishEvent(new StockFlowEvent(this, message));
    }

    /**
     * 创建可展示的库存业务异常。
     *
     * @param message 业务说明
     * @return 参数业务异常
     */
    private static ServiceException error(String message) {
        return new ServiceException(ResultCode.PARAMS_ERROR, message);
    }
}
