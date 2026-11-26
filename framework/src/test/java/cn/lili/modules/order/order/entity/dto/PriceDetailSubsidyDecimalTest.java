package cn.lili.modules.order.order.entity.dto;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import tools.jackson.databind.json.JsonMapper;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 价格明细中会员补贴和礼品卡十进制金额的旧缓存、成交快照、逐项舍入及结算基数测试。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class PriceDetailSubsidyDecimalTest {

    /**
     * 历史数字及带Double后缀的缓存读取为十进制，不重写原有金额精度。
     *
     * @param value 历史元金额文本
     */
    @ParameterizedTest
    @ValueSource(strings = {"0.29", "20", "0.30000000000000004"})
    void readsLegacyNumbersAndTypedCache(String value) {
        String historical = "{\"giftCardPrice\":" + value + ",\"paidMemberSubsidy\":" + value + "}";
        PriceDetailDTO direct = JSON.parseObject(historical, PriceDetailDTO.class);
        assertThat(direct.getGiftCardPrice()).isEqualByComparingTo(value);
        assertThat(direct.getPaidMemberSubsidy()).isEqualByComparingTo(value);

        String typed = "{\"@type\":\"cn.lili.modules.order.order.entity.dto.PriceDetailDTO\","
                + "\"giftCardPrice\":" + value + "D,\"paidMemberSubsidy\":" + value + "D}";
        FastJsonRedisSerializer<Object> serializer = new FastJsonRedisSerializer<>(Object.class);
        PriceDetailDTO restored = (PriceDetailDTO) serializer.deserialize(typed.getBytes(StandardCharsets.UTF_8));
        assertThat(restored.getGiftCardPrice()).isEqualByComparingTo(value);
        assertThat(restored.getPaidMemberSubsidy()).isEqualByComparingTo(value);
    }

    /**
     * 历史缺失及显式null补贴按既有读取约定返回0，不导致金额重算失败。
     *
     * @param historical 历史价格JSON
     */
    @ParameterizedTest
    @ValueSource(strings = {"{}", "{\"giftCardPrice\":null,\"paidMemberSubsidy\":null}"})
    void preservesLegacyZeroDefaults(String historical) {
        PriceDetailDTO restored = JSON.parseObject(historical, PriceDetailDTO.class);
        assertThat(restored.getGiftCardPrice()).isZero();
        assertThat(restored.getPaidMemberSubsidy()).isZero();
        restored.recount();
        assertThat(restored.getFlowPrice()).isZero();
    }

    /**
     * 礼品卡和平台会员补贴补回佣金计费基数，不能再次扣减商家结算。
     *
     * @param giftCard 礼品卡抵扣，单位元
     * @param coupon 券抵扣，单位元
     * @param expectedCash 现金实付，单位元
     * @param expectedBill 商家结算，单位元
     */
    @ParameterizedTest
    @CsvSource({"0,0,88,90", "20,10,58,81", "88,0,0,90", "0,10,78,81"})
    void retainsSettlementBaseAndZeroCashBehavior(String giftCard, double coupon,
                                                  double expectedCash, double expectedBill) {
        PriceDetailDTO price = new PriceDetailDTO();
        price.setGoodsPrice(java.math.BigDecimal.valueOf(100D));
        price.setPaidMemberSubsidy(new BigDecimal("12.00"));
        price.setDiscountPrice(java.math.BigDecimal.valueOf(12D));
        price.setCouponPrice(java.math.BigDecimal.valueOf(coupon));
        price.setPlatFormCommissionPoint(10D);
        price.setGiftCardPrice(new BigDecimal(giftCard));

        assertThat(price.getFlowPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(expectedCash));
        assertThat(price.getBillPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(expectedBill));
        assertThat(price.getPaidMemberSubsidy()).isEqualByComparingTo("12");
        assertThat(price.getGiftCardPrice()).isEqualByComparingTo(giftCard);
    }

    /**
     * 汇总仍逐项落位，两个不足一分的旧中间值各自舍入后合计0.02元。
     */
    @Test
    void preservesPerItemRoundingDuringAggregation() {
        PriceDetailDTO item = new PriceDetailDTO();
        item.setGiftCardPrice(new BigDecimal("0.005"));
        item.setPaidMemberSubsidy(new BigDecimal("0.005"));
        PriceDetailDTO total = new PriceDetailDTO();
        total.increase(item);
        total.increase(item);
        assertThat(total.getGiftCardPrice()).isEqualByComparingTo("0.02");
        assertThat(total.getPaidMemberSubsidy()).isEqualByComparingTo("0.02");
    }

    /**
     * 成交快照及新缓存往返保留十进制原值，HTTP默认JSON输出继续使用数字。
     */
    @Test
    void retainsSnapshotPrecisionAndNumericJson() {
        PriceDetailDTO price = new PriceDetailDTO();
        price.setGiftCardPrice(new BigDecimal("0.30000000000000004"));
        price.setPaidMemberSubsidy(new BigDecimal("90071992547409.91"));
        OrderItem orderItem = new OrderItem();
        orderItem.setPriceDetailDTO(price);
        PriceDetailDTO restored = orderItem.getPriceDetailDTO();
        assertThat(restored.getGiftCardPrice()).isEqualByComparingTo("0.30000000000000004");
        assertThat(restored.getPaidMemberSubsidy()).isEqualByComparingTo("90071992547409.91");

        FastJsonRedisSerializer<Object> serializer = new FastJsonRedisSerializer<>(Object.class);
        PriceDetailDTO cache = (PriceDetailDTO) serializer.deserialize(serializer.serialize(price));
        assertThat(cache.getGiftCardPrice()).isEqualByComparingTo(price.getGiftCardPrice());
        assertThat(cache.getPaidMemberSubsidy()).isEqualByComparingTo(price.getPaidMemberSubsidy());
        JsonMapper mapper = JsonMapper.builder().build();
        var tree = mapper.readTree(mapper.writeValueAsString(price));
        assertThat(tree.get("giftCardPrice").isNumber()).isTrue();
        assertThat(tree.get("paidMemberSubsidy").isNumber()).isTrue();
    }
}
