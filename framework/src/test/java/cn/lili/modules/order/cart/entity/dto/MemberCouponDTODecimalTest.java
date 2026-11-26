package cn.lili.modules.order.cart.entity.dto;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import tools.jackson.databind.json.JsonMapper;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 优惠券十进制分摊参数的旧购物车缓存、迭代顺序及接口数字格式兼容性测试。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class MemberCouponDTODecimalTest {

    /**
     * 实际Redis读取路径将带Double数字后缀的旧泛型Map转换为BigDecimal，避免运行时类型转换失败。
     *
     * @param number 旧缓存中的金额文本，单位元
     */
    @ParameterizedTest
    @ValueSource(strings = {"0.29D", "158.0D", "0.30000000000000004D"})
    void readsLegacyTypedCouponMapsInTradeCache(String number) {
        String coupon = "{\"@type\":\"cn.lili.modules.order.cart.entity.dto.MemberCouponDTO\","
                + "\"skuDetail\":{\"@type\":\"java.util.HashMap\",\"sku\":" + number + "}}";
        String trade = "{\"@type\":\"cn.lili.modules.order.cart.entity.dto.TradeDTO\",\"cartTypeEnum\":\"CART\","
                + "\"platformCoupon\":" + coupon + ",\"storeCoupons\":{\"@type\":\"java.util.HashMap\",\"store\":" + coupon + "}}";
        FastJsonRedisSerializer<Object> serializer = new FastJsonRedisSerializer<>(Object.class);

        TradeDTO restored = (TradeDTO) serializer.deserialize(trade.getBytes(StandardCharsets.UTF_8));

        BigDecimal expected = new BigDecimal(number.substring(0, number.length() - 1));
        assertThat(restored.getPlatformCoupon().getSkuDetail().get("sku")).isEqualByComparingTo(expected);
        assertThat(restored.getStoreCoupons().get("store").getSkuDetail().get("sku")).isEqualByComparingTo(expected);
    }

    /**
     * 新缓存往返保留超出double精确表示范围的十进制值以及LinkedHashMap尾差分配顺序。
     */
    @Test
    void roundTripsDecimalPrecisionAndAllocationOrder() {
        Map<String, BigDecimal> eligible = new LinkedHashMap<>();
        eligible.put("second", new BigDecimal("90071992547409.91"));
        eligible.put("first", new BigDecimal("0.29"));
        MemberCouponDTO coupon = new MemberCouponDTO(eligible, new MemberCoupon());
        TradeDTO trade = new TradeDTO(CartTypeEnum.CART);
        trade.setPlatformCoupon(coupon);
        trade.setStoreCoupons(Map.of("store", coupon));
        FastJsonRedisSerializer<Object> serializer = new FastJsonRedisSerializer<>(Object.class);

        TradeDTO restored = (TradeDTO) serializer.deserialize(serializer.serialize(trade));

        assertThat(restored.getPlatformCoupon().getSkuDetail().keySet()).containsExactly("second", "first");
        assertThat(restored.getPlatformCoupon().getSkuDetail().get("second")).isEqualByComparingTo("90071992547409.91");
        assertThat(restored.getStoreCoupons().get("store").getSkuDetail().get("first")).isEqualByComparingTo("0.29");
    }

    /**
     * HTTP及普通JSON继续使用数字值，旧数字请求也能解析为十进制Map。
     */
    @Test
    void keepsNumericMapValuesInJson() {
        String historical = "{\"skuDetail\":{\"sku\":0.29}}";
        JsonMapper mapper = JsonMapper.builder().build();
        MemberCouponDTO parsed = mapper.readValue(historical, MemberCouponDTO.class);
        assertThat(parsed.getSkuDetail().get("sku")).isEqualByComparingTo("0.29");
        assertThat(mapper.readTree(mapper.writeValueAsString(parsed)).get("skuDetail").get("sku").isNumber()).isTrue();
        String fastjson = JSON.toJSONString(parsed);
        assertThat(mapper.readTree(fastjson).get("skuDetail").get("sku").isNumber()).isTrue();
        assertThat(JSON.parseObject(fastjson).getJSONObject("skuDetail").getDouble("sku")).isEqualTo(0.29D);
    }
}
