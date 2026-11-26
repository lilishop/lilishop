package cn.lili.modules.order.order.entity.dto;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import tools.jackson.databind.json.JsonMapper;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 成交优惠十进制快照的历史订单、缓存和接口数字格式兼容性测试。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class DiscountPriceItemDecimalTest {

    /**
     * 历史整数、小数和科学计数金额按原文本读取，不擅自舍入或修复浮点尾数。
     *
     * @param value 历史JSON金额文本，单位元
     */
    @ParameterizedTest
    @ValueSource(strings = {"0.29", "12", "1.25E+2", "0.30000000000000004"})
    void readsHistoricalNumericSnapshotsWithoutRepricing(String value) {
        String snapshot = "{\"promotionTypeEnum\":\"COUPON\",\"discountPrice\":" + value + "}";
        String priceDetail = "{\"discountPriceDetail\":[" + snapshot + "]}";
        Order order = new Order();
        order.setPriceDetail(priceDetail);
        OrderItem item = new OrderItem();
        item.setPriceDetail(priceDetail);

        assertThat(JSON.parseObject(snapshot, DiscountPriceItem.class).getDiscountPrice())
                .isEqualByComparingTo(new BigDecimal(value));
        assertThat(order.getPriceDetailDTO().getDiscountPriceDetail().get(0).getDiscountPrice())
                .isEqualByComparingTo(new BigDecimal(value));
        assertThat(item.getPriceDetailDTO().getDiscountPriceDetail().get(0).getDiscountPrice())
                .isEqualByComparingTo(new BigDecimal(value));
        assertThat(order.getPriceDetail()).isEqualTo(priceDetail);
        assertThat(item.getPriceDetail()).isEqualTo(priceDetail);
    }

    /**
     * 缺失与显式null金额保持历史语义，不写入虚构的0元成交金额。
     *
     * @param snapshot 历史优惠明细JSON
     */
    @ParameterizedTest
    @ValueSource(strings = {"{}", "{\"discountPrice\":null}"})
    void preservesMissingHistoricalAmounts(String snapshot) {
        DiscountPriceItem item = JSON.parseObject(snapshot, DiscountPriceItem.class);
        assertThat(item.getDiscountPrice()).isNull();
        assertThat(JSON.parseObject(JSON.toJSONString(item), DiscountPriceItem.class).getDiscountPrice()).isNull();
    }

    /**
     * 成交优惠直接保存高精度计算结果，经过价格汇总及订单快照序列化仍不回转浮点。
     */
    @Test
    void retainsDecimalAmountAndRuleThroughOrderSnapshot() {
        BigDecimal amount = new BigDecimal("90071992547409.91");
        DiscountPriceItem discount = DiscountPriceItem.builder()
                .promotionTypeEnum(PromotionTypeEnum.FULL_DISCOUNT).promotionId("activity")
                .activityType("FULL_COUNT_MINUS").promotionRule("满3件减20元")
                .goodsId("goods").skuId("sku").discountPrice(amount).build();
        PriceDetailDTO skuPrice = new PriceDetailDTO();
        skuPrice.addDiscountPriceItem(discount);
        PriceDetailDTO aggregate = new PriceDetailDTO();
        aggregate.increase(skuPrice);
        Order order = new Order();
        order.setPriceDetailDTO(aggregate);
        OrderItem orderItem = new OrderItem();
        orderItem.setPriceDetailDTO(aggregate);

        for (DiscountPriceItem restored : new DiscountPriceItem[]{
                order.getPriceDetailDTO().getDiscountPriceDetail().get(0),
                orderItem.getPriceDetailDTO().getDiscountPriceDetail().get(0)}) {
            assertThat(restored.getDiscountPrice()).isEqualByComparingTo(amount);
            assertThat(restored.getPromotionId()).isEqualTo("activity");
            assertThat(restored.getPromotionRule()).isEqualTo("满3件减20元");
            assertThat(restored.getPromotionName()).isEqualTo("多件优惠");
            assertThat(restored.getGoodsId()).isEqualTo("goods");
            assertThat(restored.getSkuId()).isEqualTo("sku");
        }
    }

    /**
     * Fastjson及HTTP默认Jackson序列化继续输出数字，避免客户端加法变为字符串拼接。
     * 金额在服务端保持精确；客户端超大数字的精度保障留待接口格式整体迁移。
     */
    @Test
    void keepsNumericJsonForExistingClients() {
        DiscountPriceItem item = DiscountPriceItem.builder().discountPrice(new BigDecimal("0.29")).build();
        String fastjson = JSON.toJSONString(item);
        JsonMapper mapper = JsonMapper.builder().build();

        assertThat(mapper.readTree(fastjson).get("discountPrice").isNumber()).isTrue();
        assertThat(mapper.readTree(mapper.writeValueAsString(item)).get("discountPrice").isNumber()).isTrue();
        assertThat(JSON.parseObject(fastjson).getDouble("discountPrice")).isEqualTo(0.29D);
        assertThat(mapper.readValue("{\"discountPrice\":0.29}", DiscountPriceItem.class).getDiscountPrice())
                .isEqualByComparingTo("0.29");
    }

    /**
     * 使用实际Redis序列化器验证旧Double类型数字和新十进制数字均可读取。
     */
    @Test
    void readsLegacyTypedCacheAndRoundTripsNewDecimal() {
        FastJsonRedisSerializer<DiscountPriceItem> serializer = new FastJsonRedisSerializer<>(DiscountPriceItem.class);
        String historical = "{\"@type\":\"cn.lili.modules.order.order.entity.dto.DiscountPriceItem\","
                + "\"discountPrice\":0.29D,\"promotionTypeEnum\":\"COUPON\"}";
        DiscountPriceItem restored = serializer.deserialize(historical.getBytes(StandardCharsets.UTF_8));
        assertThat(restored.getDiscountPrice()).isEqualByComparingTo("0.29");

        DiscountPriceItem item = DiscountPriceItem.builder().discountPrice(new BigDecimal("0.30000000000000004"))
                .promotionTypeEnum(PromotionTypeEnum.COUPON).build();
        assertThat(serializer.deserialize(serializer.serialize(item)).getDiscountPrice())
                .isEqualByComparingTo(item.getDiscountPrice());
    }
}
