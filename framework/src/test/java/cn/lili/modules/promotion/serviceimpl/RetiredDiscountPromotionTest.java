package cn.lili.modules.promotion.serviceimpl;

import java.math.BigDecimal;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.order.entity.dto.DiscountPriceItem;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.cache.Cache;
import cn.lili.modules.promotion.entity.dos.BasePromotions;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.mapper.PromotionGoodsMapper;
import cn.lili.modules.promotion.service.FullDiscountService;
import cn.lili.modules.promotion.service.KanjiaActivityGoodsService;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.promotion.support.SeckillApplySalesSupport;
import cn.lili.modules.promotion.support.SkuPromotionQuerySupport;
import cn.lili.modules.promotion.tools.PromotionTools;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import cn.lili.modules.search.service.GoodsIndexService;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.Date;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 已下线活动不得通过旧促销数据或缓存继续展示、计价。
 * @author Bulbasaur
 * @since 2026-11-03
 */
class RetiredDiscountPromotionTest {
    /** 删除活动枚举后，历史优惠金额仍可读取及序列化。 */
    @ParameterizedTest
    @ValueSource(strings = {"FLASH_DISCOUNT", "NTH_ITEM_DISCOUNT"})
    void historicalDiscountRemainsReadableAfterRemovingPromotionType(String type) {
        String json = "{\"promotionTypeEnum\":\"" + type + "\",\"discountPrice\":12.5}";
        OrderItem orderItem = new OrderItem();
        orderItem.setPriceDetail("{\"discountPriceDetail\":[" + json + "]}");
        for (DiscountPriceItem item : List.of(JSON.parseObject(json, DiscountPriceItem.class),
                orderItem.getPriceDetailDTO().getDiscountPriceDetail().get(0))) {
            assertThat(item.getPromotionTypeEnum()).isNull();
            assertThat(item.getDiscountPrice()).isEqualByComparingTo("12.5");
            assertThat(item.getPromotionName()).isEqualTo("历史优惠");
            assertThat(JSON.parseObject(JSON.toJSONString(item)).getDouble("discountPrice")).isEqualTo(12.5D);
        }
    }

    /**
     * 验证构建促销映射时忽略已退役活动类型。
     *
     * @param type 类型
     */
    @ParameterizedTest
    @ValueSource(strings = {"FLASH_DISCOUNT", "NTH_ITEM_DISCOUNT"})
    void ignoresRetiredActivitiesWhenBuildingPromotionMap(String type) {
        PromotionGoods goods = new PromotionGoods();
        goods.setPromotionType(type);
        goods.setPromotionId("retired-activity");
        PromotionServiceImpl service = new PromotionServiceImpl(
                new SkuPromotionQuerySupport(null, null, null, null, null, null, null, null),
                mock(FullDiscountService.class),
                mock(PromotionGoodsService.class),
                mock(KanjiaActivityGoodsService.class));

        assertThat(service.wrapperPromotionMapList(List.of(goods))).isEmpty();
        assertThat(PromotionTypeEnum.haveStock(type)).isFalse();
    }

    /**
     * 验证当前促销结果不再展示已退役活动类型。
     */
    @Test
    void currentPromotionsDoNotAdvertiseRetiredActivities() {
        PromotionGoods retired = new PromotionGoods();
        retired.setPromotionType("FLASH_DISCOUNT");
        PromotionGoods active = new PromotionGoods();
        active.setPromotionType("SECKILL");
        PromotionGoodsService goodsService = mock(PromotionGoodsService.class);
        when(goodsService.listFindAll(any())).thenReturn(List.of(retired, active));
        PromotionServiceImpl service = new PromotionServiceImpl(
                mock(SkuPromotionQuerySupport.class),
                mock(FullDiscountService.class),
                goodsService,
                mock(KanjiaActivityGoodsService.class));

        Map<String, List<PromotionGoods>> result = service.getCurrentPromotion();
        assertThat(result).doesNotContainKey("FLASH_DISCOUNT");
        assertThat(result).containsOnlyKeys("SECKILL", "FULL_MINUS", "FULL_RATE", "FULL_GIFT");
        assertThat(result.get("SECKILL")).containsExactly(active);
        assertThat(result.get("FULL_MINUS")).isEmpty();
        assertThat(result.get("FULL_RATE")).isEmpty();
        assertThat(result.get("FULL_GIFT")).isEmpty();
    }

    /**
     * 验证清理已退役缓存活动时保留秒杀活动。
     *
     * @param type 类型
     */
    @ParameterizedTest
    @ValueSource(strings = {"FLASH_DISCOUNT", "NTH_ITEM_DISCOUNT"})
    void dropsRetiredCachedActivityAndPreservesSeckill(String type) {
        BasePromotions activity = currentActivity();
        Map<String, Object> source = Map.of(type + "-old", activity, "SECKILL-active", activity);

        assertThat(PromotionTools.filterInvalidPromotionsMap(source)).containsOnlyKeys("SECKILL-active");
        assertThat(source).hasSize(2);
    }

    /**
     * 验证失效活动不能覆盖SKU促销价格。
     *
     * @param type 类型
     */
    @ParameterizedTest
    @ValueSource(strings = {"FLASH_DISCOUNT", "NTH_ITEM_DISCOUNT"})
    void staleActivityCannotSetSkuPromotionPrice(String type) {
        GoodsIndex index = new GoodsIndex();
        index.setPromotionMapJson(JSON.toJSONString(Map.of(type + "-old", currentActivity())));
        GoodsIndexService indexService = mock(GoodsIndexService.class);
        when(indexService.findById("sku")).thenReturn(index);
        PromotionGoodsServiceImpl service = new PromotionGoodsServiceImpl(
                mock(PromotionGoodsMapper.class),
                mock(SeckillApplySalesSupport.class),
                mock(SkuPromotionQuerySupport.class),
                indexService,
                mock(Cache.class));
        GoodsSku sku = new GoodsSku();
        sku.setId("sku");
        sku.setPrice(new BigDecimal("100"));
        sku.setPromotionFlag(true);
        sku.setPromotionPrice(new BigDecimal("1"));

        assertThat(service.getCurrentGoodsPromotion(sku, CartTypeEnum.CART.name())).isNullOrEmpty();
        assertThat(sku.getPromotionFlag()).isFalse();
        assertThat(sku.getPromotionPrice()).isNull();
        assertThat(sku.getPrice()).isEqualByComparingTo("100");
    }

    /**
     * 构造处于有效时间范围内的促销活动。
     *
     * @return 处于有效时间范围内的促销活动
     */
    private BasePromotions currentActivity() {
        BasePromotions activity = new BasePromotions();
        activity.setId("activity");
        activity.setStartTime(new Date(System.currentTimeMillis() - 60_000));
        activity.setEndTime(new Date(System.currentTimeMillis() + 60_000));
        return activity;
    }
}
