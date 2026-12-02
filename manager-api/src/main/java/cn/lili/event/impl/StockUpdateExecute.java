package cn.lili.event.impl;

import cn.lili.modules.promotion.service.PickupCardOrderService;
import cn.lili.modules.promotion.service.PickupCardService;
import cn.hutool.core.convert.Convert;
import cn.lili.cache.Cache;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.event.OrderStatusChangeEvent;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.CardKeyService;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dto.OrderMessage;
import cn.lili.modules.order.order.entity.enums.OrderTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.promotion.entity.dos.KanjiaActivity;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.stock.entity.dto.StockFlowMessage;
import cn.lili.modules.stock.entity.enums.StockFlowDirectionEnum;
import cn.lili.modules.stock.entity.enums.StockFlowTypeEnum;
import cn.lili.modules.stock.event.StockFlowEvent;
import org.springframework.context.ApplicationEventPublisher;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.KanjiaActivityGoodsDTO;
import cn.lili.modules.promotion.entity.dto.search.PromotionGoodsSearchParams;
import cn.lili.modules.promotion.entity.vos.PointsGoodsVO;
import cn.lili.modules.promotion.service.KanjiaActivityGoodsService;
import cn.lili.modules.promotion.service.KanjiaActivityService;
import cn.lili.modules.promotion.service.PointsGoodsService;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Collections;
import java.util.Objects;

/**
 * 库存扣减，他表示了订单状态是否出库成功
 * 提货卡取消单向调用兑换服务恢复库存，兑换服务不依赖本事件处理器，无需延迟注入。
 *
 * @author Chopper
 * @since 2020-07-03 11:20
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class StockUpdateExecute implements OrderStatusChangeEvent {

    /**
     * 出库失败消息
     */
    static String outOfStockMessage = "库存不足，出库失败";
    /**
     * PAID 消息处理锁 TTL（秒）
     */
    private static final long PAID_HANDLE_LOCK_SECONDS = 120L;
    private static final String PAID_HANDLE_LOCK_PREFIX = "order:paid:handle:";
    /**
     * 分布式锁释放 Lua 脚本（比对 token 一致才删除，保证原子性）
     */
    private static final DefaultRedisScript<Long> UNLOCK_SCRIPT = new DefaultRedisScript<>(
            "if redis.call('get', KEYS[1]) == ARGV[1] then return redis.call('del', KEYS[1]) else return 0 end",
            Long.class
    );

    /** 提货卡订单关联服务 */
    private final PickupCardOrderService pickupCardOrderService;
    /** 字符串 Redis 模板 */
    private final StringRedisTemplate stringRedisTemplate;
    /** 库存扣减 Lua 脚本 */
    private final DefaultRedisScript<Boolean> quantityScript;
    /** 订单服务 */
    private final OrderService orderService;
    /** 商品 SKU 服务 */
    private final GoodsSkuService goodsSkuService;
    /** 促销商品服务 */
    private final PromotionGoodsService promotionGoodsService;
    /** 缓存服务 */
    private final Cache cache;
    /** 砍价活动服务 */
    private final KanjiaActivityService kanjiaActivityService;
    /** 砍价活动商品服务 */
    private final KanjiaActivityGoodsService kanjiaActivityGoodsService;
    /** 积分商品服务 */
    private final PointsGoodsService pointsGoodsService;
    /** 电子卡券卡密服务 */
    private final CardKeyService cardKeyService;
    /** Spring 应用事件发布器 */
    private final ApplicationEventPublisher applicationEventPublisher;
    /** 提货卡服务 */
    private final PickupCardService pickupCardService;

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void orderChange(OrderMessage orderMessage) {

        switch (orderMessage.getNewStatus()) {
            case PAID: {
                String orderSn = orderMessage.getOrderSn();
                String lockKey = PAID_HANDLE_LOCK_PREFIX + orderSn;
                // PAID 并发锁，避免多消费者重复履约或与旧版 virtualOrderConfirm 竞态
                String lockToken = orderSn + ":" + System.nanoTime();
                Boolean locked = stringRedisTemplate.opsForValue()
                        .setIfAbsent(lockKey, lockToken, Duration.ofSeconds(PAID_HANDLE_LOCK_SECONDS));
                if (!Boolean.TRUE.equals(locked)) {
                    log.info("PAID 消息跳过，其他消费者处理中，orderSn={}", orderSn);
                    break;
                }
                try {
                    handlePaidOrder(orderMessage);
                } finally {
                    stringRedisTemplate.execute(UNLOCK_SCRIPT, Collections.singletonList(lockKey), lockToken);
                }
                break;
            }
            case CANCELLED: {
                //获取订单详情
                OrderDetailVO order = orderService.queryDetail(orderMessage.getOrderSn());
                if (order.getOrder() != null && "LOTTERY".equals(order.getOrder().getOrderPromotionType())) break;
                if (order.getOrder() != null
                        && OrderTypeEnum.E_COUPON.name().equals(order.getOrder().getOrderType())) {
                    handleECouponCancelled(order);
                    break;
                }
                // 提货卡已在兑换事务扣库存，取消仅幂等恢复商品，不回卡。
                if (pickupCardOrderService.isPickupOrder(order.getOrder().getSn())) {
                    pickupCardService.releaseCancelledStock(order);
                    break;
                }
                //判定是否已支付 并且 非库存不足导致库存回滚 则需要考虑订单库存返还业务
                if (order.getOrder().getPayStatus().equals(PayStatusEnum.PAID.name())
                        && !order.getOrder().getCancelReason().equals(outOfStockMessage)) {
                    //库存key 和 还原数量
                    List<String> keys = new ArrayList<>();
                    List<String> values = new ArrayList<>();

                    //返还商品库存，促销库存不与返还，不然前台展示层有展示逻辑错误
                    for (OrderItem orderItem : order.getOrderItems()) {
                        keys.add(GoodsSkuService.getStockCacheKey(orderItem.getSkuId()));
                        int i = orderItem.getNum();
                        values.add(Integer.toString(i));
                        setPromotionStock(keys, values, orderItem, false);
                    }
                    //批量脚本执行库存回退
                    Boolean skuResult = stringRedisTemplate.execute(quantityScript, keys, values.toArray());

                    //返还失败，则记录日志
                    if (Boolean.FALSE.equals(skuResult)) {
                        log.error("库存回退异常，keys：{},回复库存值为: {}", keys, values);
                    }
                    rollbackOrderStock(order);
                    publishOrderStockFlow(order, StockFlowTypeEnum.ORDER_CANCEL, StockFlowDirectionEnum.IN);
                }
                break;
            }
            default:
                break;
        }
    }

    /**
     * PAID 消息处理：E_COUPON 仅扣促销 Redis 库存，卡池由 afterOrderConfirm 履约。
     */
    private void handlePaidOrder(OrderMessage orderMessage) {
        OrderDetailVO order = orderService.queryDetail(orderMessage.getOrderSn());
        Order orderHeader = order.getOrder();
        // 商品奖已在中奖事务预留一件，重放付款消息也不能再扣库存或触发普通确认流程。
        if (orderHeader != null && "LOTTERY".equals(orderHeader.getOrderPromotionType())) return;
        if (orderHeader != null && pickupCardOrderService.isPickupOrder(orderHeader.getSn())) {
            if (OrderStatusEnum.PAID.name().equals(orderHeader.getOrderStatus())) {
                orderService.afterOrderConfirm(orderHeader.getSn());
            }
            return;
        }
        if (orderHeader != null && OrderTypeEnum.E_COUPON.name().equals(orderHeader.getOrderType())) {
            if (OrderStatusEnum.COMPLETED.name().equals(orderHeader.getOrderStatus())) {
                log.info("E_COUPON PAID 跳过，订单已完成，orderSn={}", orderMessage.getOrderSn());
                return;
            }
            // 非 PAID+PAID 态（如满赠子单尚未就绪）跳过，避免误入 afterOrderConfirm
            if (!cardKeyService.isECouponFulfillmentEligible(orderHeader)) {
                log.info("E_COUPON PAID 跳过，状态不满足履约门禁，orderSn={}，orderStatus={}，payStatus={}",
                        orderMessage.getOrderSn(), orderHeader.getOrderStatus(), orderHeader.getPayStatus());
                return;
            }
            if (!deductPromotionStockOnly(order)) {
                errorOrder(orderMessage.getOrderSn());
                return;
            }
            orderService.afterOrderConfirm(orderMessage.getOrderSn());
            return;
        }
        if (orderHeader != null && OrderTypeEnum.APPOINTMENT.name().equals(orderHeader.getOrderType())) {
            if (!PayStatusEnum.PAID.name().equals(orderHeader.getPayStatus())) {
                log.info("APPOINTMENT PAID 跳过，支付状态不满足，orderSn={}", orderMessage.getOrderSn());
                return;
            }
            orderService.afterOrderConfirm(orderMessage.getOrderSn());
            return;
        }
        //库存key 和 扣减数量
        List<String> keys = new ArrayList<>();
        List<String> values = new ArrayList<>();
        for (OrderItem orderItem : order.getOrderItems()) {
            keys.add(GoodsSkuService.getStockCacheKey(orderItem.getSkuId()));
            int i = -orderItem.getNum();
            values.add(Integer.toString(i));
            setPromotionStock(keys, values, orderItem, true);
        }

        List<Integer> stocks = cache.multiGet(keys);
        //如果缓存中不存在存在等量的库存值，则重新写入缓存，防止缓存击穿导致无法下单
        checkStocks(keys, stocks, order);

        //库存扣除结果
        Boolean skuResult = stringRedisTemplate.execute(quantityScript, keys, values.toArray());
        //如果库存扣减都成功，则记录成交订单
        if (Boolean.TRUE.equals(skuResult)) {
            log.info("库存扣减成功,参数为{};{}", keys, values);
            orderService.afterOrderConfirm(orderMessage.getOrderSn());
            synchroDB(order);
            publishOrderStockFlow(order, StockFlowTypeEnum.ORDER_PAID, StockFlowDirectionEnum.OUT);
        } else {
            log.info("库存扣件失败，变更缓存key{} 变更缓存value{}", keys, values);
            //失败之后取消订单
            this.errorOrder(orderMessage.getOrderSn());
        }
    }


    /**
     * 校验库存缓存是否完整
     * <p>
     * 关键修复：必须保证 keys 中每一个 SKU 对应的缓存均存在（allMatch(Objects::nonNull)）。
     * 若仅部分存在，原有 anyMatch 会误判为已命中，导致 Lua 脚本因获取到 nil 返回库存不足而错误取消已付款订单。
     *
     * @param keys   待扣减的缓存 key 集合
     * @param stocks Redis 中批量查出的库存值列表
     * @param order  订单详情
     */
    private void checkStocks(List<String> keys, List<Integer> stocks, OrderDetailVO order) {
        if (stocks != null && stocks.size() == keys.size() && !stocks.isEmpty() && stocks.stream().allMatch(Objects::nonNull)) {
            return;
        }
        initSkuCache(order.getOrderItems());
        initPromotionCache(order.getOrderItems());
    }

    /**
     * 缓存中sku库存值不存在时，将不存在的信息重新写入一边
     *
     * @param orderItems
     */
    private void initSkuCache(List<OrderItem> orderItems) {
        orderItems.forEach(orderItem -> {
            //如果不存在
            if (!cache.hasKey(GoodsSkuService.getStockCacheKey(orderItem.getSkuId()))) {
                //内部会自动写入，这里不需要进行二次处理
                goodsSkuService.getStock(orderItem.getSkuId());
            }
        });
    }

    /**
     * 初始化促销商品缓存
     *
     * @param orderItems
     */
    private void initPromotionCache(List<OrderItem> orderItems) {

        //如果促销类型需要库存判定，则做对应处理
        orderItems.forEach(orderItem -> {
            if (orderItem.getPromotionType() != null) {
                String[] skuPromotions = orderItem.getPromotionType().split(",");
                for (int i = 0; i < skuPromotions.length; i++) {
                    int currentIndex = i;
                    //如果此促销有库存概念，则计入
                    Arrays.stream(PromotionTypeEnum.haveStockPromotion).filter(promotionTypeEnum -> promotionTypeEnum.name().equals(skuPromotions[currentIndex]))
                            .findFirst()
                            .ifPresent(promotionTypeEnum -> {
                                String promotionId = orderItem.getPromotionId().split(",")[currentIndex];
                                String cacheKey = PromotionGoodsService.getPromotionGoodsStockCacheKey(promotionTypeEnum, promotionId, orderItem.getSkuId());

                                switch (promotionTypeEnum) {
                                    case KANJIA:
                                        cache.put(cacheKey, kanjiaActivityGoodsService.getKanjiaGoodsBySkuId(orderItem.getSkuId()).getStock());
                                        return;
                                    case POINTS_GOODS:
                                        cache.put(cacheKey, pointsGoodsService.getPointsGoodsDetailBySkuId(orderItem.getSkuId()).getActiveStock());
                                        return;
                                    case SECKILL:
                                    case PINTUAN:
                                        cache.put(cacheKey, promotionGoodsService.getPromotionGoodsStock(promotionTypeEnum, promotionId, orderItem.getSkuId()));
                                        return;
                                    default:
                                        break;
                                }
                            });
                }

            }
        });
    }


    /**
     * E_COUPON 取消：回滚促销库存，释放拼团预占或作废已分配卡密。
     */
    private void handleECouponCancelled(OrderDetailVO order) {
        if (order.getOrder().getPayStatus().equals(PayStatusEnum.PAID.name())
                && !order.getOrder().getCancelReason().equals(outOfStockMessage)) {
            List<String> keys = new ArrayList<>();
            List<String> values = new ArrayList<>();
            for (OrderItem orderItem : order.getOrderItems()) {
                setPromotionStock(keys, values, orderItem, false);
            }
            if (!keys.isEmpty()) {
                Boolean promoResult = stringRedisTemplate.execute(quantityScript, keys, values.toArray());
                if (Boolean.FALSE.equals(promoResult)) {
                    log.error("E_COUPON 促销库存回退异常，keys：{}, 回复库存值为: {}", keys, values);
                }
                synchroPromotionOnly(order);
            }
        }
        cardKeyService.releaseReservation(order.getOrder().getSn());
        cardKeyService.voidOnSystemFailure(order.getOrder().getSn());
    }

    /**
     * E_COUPON 仅扣减促销 Redis 库存（不扣 SKU 镜像库存）。
     */
    private boolean deductPromotionStockOnly(OrderDetailVO order) {
        List<String> keys = new ArrayList<>();
        List<String> values = new ArrayList<>();
        for (OrderItem orderItem : order.getOrderItems()) {
            setPromotionStock(keys, values, orderItem, true);
        }
        if (keys.isEmpty()) {
            return true;
        }
        initPromotionCache(order.getOrderItems());
        Boolean promoResult = stringRedisTemplate.execute(quantityScript, keys, values.toArray());
        if (Boolean.TRUE.equals(promoResult)) {
            log.info("E_COUPON 促销库存扣减成功,参数为{};{}", keys, values);
            synchroPromotionOnly(order);
            return true;
        }
        log.info("E_COUPON 促销库存扣减失败，变更缓存key{} 变更缓存value{}", keys, values);
        return false;
    }

    /**
     * 同步促销库存至 DB（E_COUPON 不更新 SKU Redis 镜像库存）。
     */
    private void synchroPromotionOnly(OrderDetailVO order) {
        List<PromotionGoods> promotionGoods = new ArrayList<>();
        List<String> promotionKey = new ArrayList<>();
        for (OrderItem orderItem : order.getOrderItems()) {
            if (null != orderItem.getPromotionType() && null != orderItem.getPromotionId()) {
                String[] skuPromotions = orderItem.getPromotionType().split(",");
                for (int i = 0; i < skuPromotions.length; i++) {
                    int currentIndex = i;
                    Arrays.stream(PromotionTypeEnum.haveStockPromotion)
                            .filter(promotionTypeEnum -> promotionTypeEnum.name().equals(skuPromotions[currentIndex]))
                            .findFirst()
                            .ifPresent(promotionTypeEnum -> {
                                String promotionId = orderItem.getPromotionId().split(",")[currentIndex];
                                if (promotionTypeEnum.equals(PromotionTypeEnum.KANJIA)) {
                                    KanjiaActivity kanjiaActivity = kanjiaActivityService.getById(promotionId);
                                    KanjiaActivityGoodsDTO kanjiaActivityGoodsDTO =
                                            kanjiaActivityGoodsService.getKanjiaGoodsDetail(kanjiaActivity.getKanjiaActivityGoodsId());
                                    Integer stock = Integer.parseInt(cache.get(
                                            PromotionGoodsService.getPromotionGoodsStockCacheKey(
                                                    promotionTypeEnum, promotionId, orderItem.getSkuId())).toString());
                                    kanjiaActivityGoodsDTO.setStock(stock);
                                    kanjiaActivityGoodsService.updateById(kanjiaActivityGoodsDTO);
                                } else if (promotionTypeEnum.equals(PromotionTypeEnum.POINTS_GOODS)) {
                                    PointsGoodsVO pointsGoodsVO = pointsGoodsService.getPointsGoodsDetail(promotionId);
                                    Integer stock = Integer.parseInt(cache.get(
                                            PromotionGoodsService.getPromotionGoodsStockCacheKey(
                                                    promotionTypeEnum, promotionId, orderItem.getSkuId())).toString());
                                    pointsGoodsVO.setActiveStock(stock);
                                    pointsGoodsService.updateById(pointsGoodsVO);
                                } else {
                                    PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
                                    searchParams.setPromotionType(promotionTypeEnum.name());
                                    searchParams.setPromotionId(promotionId);
                                    searchParams.setSkuId(orderItem.getSkuId());
                                    PromotionGoods pGoods = promotionGoodsService.getPromotionsGoods(searchParams);
                                    promotionKey.add(PromotionGoodsService.getPromotionGoodsStockCacheKey(
                                            promotionTypeEnum, promotionId, orderItem.getSkuId()));
                                    if (pGoods != null) {
                                        promotionGoods.add(pGoods);
                                    }
                                }
                            });
                }
            }
        }
        if (!promotionKey.isEmpty()) {
            List promotionStocks = cache.multiGet(promotionKey);
            for (int i = 0; i < promotionKey.size(); i++) {
                promotionGoods.get(i).setQuantity(Convert.toInt(promotionStocks.get(i).toString()));
                Integer num = promotionGoods.get(i).getNum();
                promotionGoods.get(i).setNum((num != null ? num : 0) + order.getOrder().getGoodsNum());
            }
            promotionGoodsService.updatePromotionGoodsStock(promotionGoods);
        }
    }

    /**
     * 订单出库失败
     *
     * @param orderSn 失败入库订单信息
     */
    private void errorOrder(String orderSn) {
        orderService.systemCancel(orderSn, outOfStockMessage, true);
    }


    /**
     * 写入需要更改促销库存的商品
     *
     * @param keys   缓存key值
     * @param values 缓存value值
     * @param sku    购物车信息
     */
    private void setPromotionStock(List<String> keys, List<String> values, OrderItem sku, boolean deduction) {
        if (sku.getPromotionType() != null) {
            //如果此促销有库存概念，则计入
            String[] skuPromotions = sku.getPromotionType().split(",");
            for (int i = 0; i < skuPromotions.length; i++) {
                int currentIndex = i;
                Arrays.stream(PromotionTypeEnum.haveStockPromotion).filter(promotionTypeEnum -> promotionTypeEnum.name().equals(skuPromotions[currentIndex]))
                        .findFirst()
                        .ifPresent(promotionTypeEnum -> {
                            keys.add(PromotionGoodsService.getPromotionGoodsStockCacheKey(promotionTypeEnum, sku.getPromotionId().split(",")[currentIndex], sku.getSkuId()));
                            int num = deduction ? -sku.getNum() : sku.getNum();
                            values.add(Integer.toString(num));
                        });
            }
        }
    }


    /**
     * 同步库存和促销库存
     * <p>
     * 需修改：DB：商品库存、Sku商品库存、活动商品库存
     * 1.获取需要修改的Sku列表、活动商品列表
     * 2.写入sku商品库存，批量修改
     * 3.写入促销商品的卖出数量、剩余数量,批量修改
     * 4.调用方法修改商品库存
     *
     * @param order 订单
     */
    private void synchroDB(OrderDetailVO order) {

        //sku商品
        List<GoodsSku> goodsSkus = new ArrayList<>();
        //促销商品
        List<PromotionGoods> promotionGoods = new ArrayList<>();
        //sku库存key 集合
        List<String> skuKeys = new ArrayList<>();
        //促销库存key 集合
        List<String> promotionKey = new ArrayList<>();

        //循环订单
        for (OrderItem orderItem : order.getOrderItems()) {
            skuKeys.add(GoodsSkuService.getStockCacheKey(orderItem.getSkuId()));

            GoodsSku goodsSku = new GoodsSku();
            goodsSku.setId(orderItem.getSkuId());
            goodsSku.setGoodsId(orderItem.getGoodsId());
            //如果有促销信息
            if (null != orderItem.getPromotionType() && null != orderItem.getPromotionId()) {
                //如果促销有库存信息
                String[] skuPromotions = orderItem.getPromotionType().split(",");
                for (int i = 0; i < skuPromotions.length; i++) {
                    int currentIndex = i;
                    Arrays.stream(PromotionTypeEnum.haveStockPromotion).filter(promotionTypeEnum -> promotionTypeEnum.name().equals(skuPromotions[currentIndex]))
                            .findFirst()
                            .ifPresent(promotionTypeEnum -> {
                                //修改砍价商品库存
                                String promotionId = orderItem.getPromotionId().split(",")[currentIndex];

                                //修改砍价商品库存
                                if (promotionTypeEnum.equals(PromotionTypeEnum.KANJIA)) {
                                    KanjiaActivity kanjiaActivity = kanjiaActivityService.getById(promotionId);
                                    KanjiaActivityGoodsDTO kanjiaActivityGoodsDTO = kanjiaActivityGoodsService.getKanjiaGoodsDetail(kanjiaActivity.getKanjiaActivityGoodsId());

                                    Integer stock = Integer.parseInt(cache.get(PromotionGoodsService.getPromotionGoodsStockCacheKey(promotionTypeEnum, promotionId, orderItem.getSkuId())).toString());
                                    kanjiaActivityGoodsDTO.setStock(stock);

                                    kanjiaActivityGoodsService.updateById(kanjiaActivityGoodsDTO);
                                    //修改积分商品库存
                                } else if (promotionTypeEnum.equals(PromotionTypeEnum.POINTS_GOODS)) {
                                    PointsGoodsVO pointsGoodsVO = pointsGoodsService.getPointsGoodsDetail(promotionId);
                                    Integer stock = Integer.parseInt(cache.get(PromotionGoodsService.getPromotionGoodsStockCacheKey(promotionTypeEnum, promotionId, orderItem.getSkuId())).toString());
                                    pointsGoodsVO.setActiveStock(stock);
                                    pointsGoodsService.updateById(pointsGoodsVO);
                                } else {
                                    PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
                                    searchParams.setPromotionType(promotionTypeEnum.name());
                                    searchParams.setPromotionId(promotionId);
                                    searchParams.setSkuId(orderItem.getSkuId());
                                    PromotionGoods pGoods = promotionGoodsService.getPromotionsGoods(searchParams);
                                    //记录需要更新的促销库存信息
                                    promotionKey.add(
                                            PromotionGoodsService.getPromotionGoodsStockCacheKey(
                                                    promotionTypeEnum,
                                                    promotionId, orderItem.getSkuId())
                                    );
                                    if (pGoods != null) {
                                        promotionGoods.add(pGoods);
                                    }
                                }
                            });
                }

            }
            goodsSkus.add(goodsSku);
        }

        //批量获取商品库存
        List skuStocks = cache.multiGet(skuKeys);
        //循环写入商品库存
        if (skuStocks != null) {
            for (int i = 0; i < skuStocks.size(); i++) {
                Object stockObj = skuStocks.get(i);
                if (stockObj != null) {
                    goodsSkus.get(i).setQuantity(Convert.toInt(stockObj));
                }
            }
        }

        //促销库存处理
        if (!promotionKey.isEmpty()) {
            List promotionStocks = cache.multiGet(promotionKey);
            if (promotionStocks != null) {
                for (int i = 0; i < promotionKey.size() && i < promotionStocks.size(); i++) {
                    Object pStockObj = promotionStocks.get(i);
                    if (pStockObj != null) {
                        promotionGoods.get(i).setQuantity(Convert.toInt(pStockObj));
                    }
                    Integer num = promotionGoods.get(i).getNum();
                    promotionGoods.get(i).setNum((num != null ? num : 0) + order.getOrder().getGoodsNum());
                }
            }
            promotionGoodsService.updatePromotionGoodsStock(promotionGoods);
        }
        //商品库存，包含sku库存集合，批量更新商品库存相关
        goodsSkuService.updateGoodsStock(goodsSkus);

        log.info("订单确认，库存同步：商品信息--{}；促销信息---{}", goodsSkus, promotionGoods);

    }

    /**
     * 恢复商品库存
     *
     * @param order 订单
     */
    private void rollbackOrderStock(OrderDetailVO order) {

        //sku商品
        List<GoodsSku> goodsSkus = new ArrayList<>();
        //sku库存key 集合
        List<String> skuKeys = new ArrayList<>();
        //促销商品
        List<PromotionGoods> promotionGoods = new ArrayList<>();
        //促销库存key 集合
        List<String> promotionKey = new ArrayList<>();

        //循环订单
        for (OrderItem orderItem : order.getOrderItems()) {
            skuKeys.add(GoodsSkuService.getStockCacheKey(orderItem.getSkuId()));

            GoodsSku goodsSku = new GoodsSku();
            goodsSku.setId(orderItem.getSkuId());
            goodsSku.setGoodsId(orderItem.getGoodsId());
            //如果有促销信息
            if (null != orderItem.getPromotionType() && null != orderItem.getPromotionId()) {

                //如果促销有库存信息
                String[] skuPromotions = orderItem.getPromotionType().split(",");
                for (int i = 0; i < skuPromotions.length; i++) {
                    int currentIndex = i;
                    Arrays.stream(PromotionTypeEnum.haveStockPromotion).filter(promotionTypeEnum -> promotionTypeEnum.name().equals(skuPromotions[currentIndex]))
                            .findFirst()
                            .ifPresent(promotionTypeEnum -> {
                                //修改砍价商品库存
                                String promotionId = orderItem.getPromotionId().split(",")[currentIndex];
                                //修改砍价商品库存
                                if (promotionTypeEnum.equals(PromotionTypeEnum.KANJIA)) {
                                    KanjiaActivity kanjiaActivity = kanjiaActivityService.getById(promotionId);
                                    KanjiaActivityGoodsDTO kanjiaActivityGoodsDTO = kanjiaActivityGoodsService.getKanjiaGoodsDetail(kanjiaActivity.getKanjiaActivityGoodsId());

                                    Integer stock = Integer.parseInt(cache.get(PromotionGoodsService.getPromotionGoodsStockCacheKey(promotionTypeEnum, promotionId, orderItem.getSkuId())).toString());
                                    kanjiaActivityGoodsDTO.setStock(stock);

                                    kanjiaActivityGoodsService.updateById(kanjiaActivityGoodsDTO);
                                    //修改积分商品库存
                                } else if (promotionTypeEnum.equals(PromotionTypeEnum.POINTS_GOODS)) {
                                    PointsGoodsVO pointsGoodsVO = pointsGoodsService.getPointsGoodsDetail(promotionId);
                                    Integer stock = Integer.parseInt(cache.get(PromotionGoodsService.getPromotionGoodsStockCacheKey(promotionTypeEnum, promotionId, orderItem.getSkuId())).toString());
                                    pointsGoodsVO.setActiveStock(stock);
                                    pointsGoodsService.updateById(pointsGoodsVO);
                                } else {
                                    PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
                                    searchParams.setPromotionType(promotionTypeEnum.name());
                                    searchParams.setPromotionId(promotionId);
                                    searchParams.setSkuId(orderItem.getSkuId());
                                    PromotionGoods pGoods = promotionGoodsService.getPromotionsGoods(searchParams);
                                    //记录需要更新的促销库存信息
                                    promotionKey.add(
                                            PromotionGoodsService.getPromotionGoodsStockCacheKey(
                                                    promotionTypeEnum,
                                                    promotionId, orderItem.getSkuId())
                                    );
                                    if (pGoods != null) {
                                        promotionGoods.add(pGoods);
                                    }
                                }
                            });
                }


            }
            goodsSkus.add(goodsSku);
        }

        //循环订单
        for (OrderItem orderItem : order.getOrderItems()) {
            skuKeys.add(GoodsSkuService.getStockCacheKey(orderItem.getSkuId()));
            GoodsSku goodsSku = new GoodsSku();
            goodsSku.setId(orderItem.getSkuId());
            goodsSku.setGoodsId(orderItem.getGoodsId());
            goodsSkus.add(goodsSku);
        }
        //批量获取商品库存
        List skuStocks = cache.multiGet(skuKeys);
        //循环写入商品SKU库存
        for (int i = 0; i < skuStocks.size(); i++) {
            goodsSkus.get(i).setQuantity(Convert.toInt(skuStocks.get(i).toString()));
        }
        //促销库存处理
        if (!promotionKey.isEmpty()) {
            List promotionStocks = cache.multiGet(promotionKey);
            if (promotionStocks != null) {
                for (int i = 0; i < promotionKey.size() && i < promotionStocks.size(); i++) {
                    Object pStockObj = promotionStocks.get(i);
                    if (pStockObj != null) {
                        promotionGoods.get(i).setQuantity(Convert.toInt(pStockObj));
                    }
                    Integer num = promotionGoods.get(i).getNum();
                    promotionGoods.get(i).setNum((num != null ? num : 0) + order.getOrder().getGoodsNum());
                }
            }
            promotionGoodsService.updatePromotionGoodsStock(promotionGoods);
        }
        log.info("订单取消，库存还原：{}", goodsSkus);
        //批量修改商品库存
        goodsSkuService.updateGoodsStock(goodsSkus);

    }

    /**
     * 发布订单交易库存流水事件（支付扣减或取消还原）
     *
     * @param order     订单详情
     * @param flowType  流水变动类型（ORDER_PAID 或 ORDER_CANCEL）
     * @param direction 流水变动方向（OUT 或 IN）
     */
    private void publishOrderStockFlow(OrderDetailVO order, StockFlowTypeEnum flowType, StockFlowDirectionEnum direction) {
        if (order == null || order.getOrder() == null || order.getOrderItems() == null || order.getOrderItems().isEmpty()) {
            return;
        }
        Order orderHeader = order.getOrder();
        String operator = CharSequenceUtil.isNotEmpty(orderHeader.getMemberName()) ? orderHeader.getMemberName() : "buyer";
        List<StockFlowMessage> messages = new ArrayList<>();
        boolean isOut = StockFlowDirectionEnum.OUT.equals(direction);

        for (OrderItem item : order.getOrderItems()) {
            if (item.getNum() == null || item.getNum() <= 0) {
                continue;
            }
            GoodsSku goodsSku = goodsSkuService.getById(item.getSkuId());
            if (goodsSku == null) {
                continue;
            }
            if (GoodsTypeEnum.E_COUPON.name().equals(goodsSku.getGoodsType())) {
                continue;
            }
            int afterStock = goodsSku.getQuantity() != null ? goodsSku.getQuantity() : 0;
            int qty = item.getNum();
            int beforeStock = isOut ? afterStock + qty : afterStock - qty;

            StockFlowMessage message = StockFlowMessage.builder()
                    .storeId(orderHeader.getStoreId())
                    .goodsId(item.getGoodsId())
                    .skuId(item.getSkuId())
                    .goodsName(item.getGoodsName())
                    .specs(item.getSpecs())
                    .flowType(flowType.name())
                    .direction(direction.name())
                    .quantity(qty)
                    .beforeStock(beforeStock)
                    .afterStock(afterStock)
                    .bizSn(orderHeader.getSn())
                    .operator(operator)
                    .remark(isOut ? "订单支付成功出库" : "订单取消库存回退")
                    .build();
            messages.add(message);
        }

        if (!messages.isEmpty()) {
            applicationEventPublisher.publishEvent(new StockFlowEvent(this, messages));
        }
    }
}
