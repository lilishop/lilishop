package cn.lili.modules.order.order.entity.dto;

import cn.lili.cache.config.redis.FastJsonRedisSerializer;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.cart.entity.vo.PriceDetailVO;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.Trade;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.api.Test;
import tools.jackson.databind.json.JsonMapper;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 价格明细主体的十进制精度、历史缓存、结算规则及订单实体写入回归测试。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class PriceDetailDecimalTest {

    /**
     * 大金额的分位增减和改价不经过浮点；样本用于精度验证，不代表订单表允许的金额上限。
     */
    @Test
    void retainsCentsBeyondDoublePrecisionThroughSnapshotAndView() {
        PriceDetailDTO price = new PriceDetailDTO();
        price.setOriginalPrice(new BigDecimal("90071992547409.91"));
        price.setGoodsPrice(new BigDecimal("90071992547409.91"));
        price.setFreightPrice(new BigDecimal("0.10"));
        price.setDiscountPrice(new BigDecimal("0.01"));
        price.setCouponPrice(new BigDecimal("0.02"));
        price.setGiftCardPrice(new BigDecimal("0.03"));
        price.setUpdatePrice(new BigDecimal("-0.05"));
        assertThat(price.getFlowPrice()).isEqualByComparingTo("90071992547409.90");
        assertThat(price.getBillPrice()).isEqualByComparingTo("90071992547409.93");

        OrderItem item = new OrderItem();
        item.setPriceDetailDTO(price);
        PriceDetailDTO restored = item.getPriceDetailDTO();
        assertThat(restored.getOriginalPrice()).isEqualByComparingTo("90071992547409.91");
        assertThat(restored.getFlowPrice()).isEqualByComparingTo(price.getFlowPrice());
        assertThat(restored.getBillPrice()).isEqualByComparingTo(price.getBillPrice());
        PriceDetailVO view = new PriceDetailVO(restored);
        assertThat(view.getOriginalPrice()).isEqualByComparingTo("90071992547409.91");
        assertThat(view.getFinalePrice()).isEqualByComparingTo("90071992547409.90");

        FastJsonRedisSerializer<Object> serializer = new FastJsonRedisSerializer<>(Object.class);
        PriceDetailDTO cache = (PriceDetailDTO) serializer.deserialize(serializer.serialize(price));
        assertThat(cache.getFlowPrice()).isEqualByComparingTo(price.getFlowPrice());
        JsonMapper mapper = JsonMapper.builder().build();
        String response = mapper.writeValueAsString(price);
        assertThat(mapper.readTree(response).get("flowPrice").isNumber()).isTrue();
        assertThat(mapper.readValue(response, PriceDetailDTO.class).getFlowPrice()).isEqualByComparingTo(price.getFlowPrice());
    }

    /**
     * 带Double数字后缀的历史缓存可读取为十进制，负改价差额不被清零。
     */
    @Test
    void readsLegacyTypedMoneyAndSignedAdjustment() {
        String historical = "{\"@type\":\"cn.lili.modules.order.order.entity.dto.PriceDetailDTO\","
                + "\"goodsPrice\":0.29D,\"freightPrice\":0.10D,\"discountPrice\":0.01D,"
                + "\"couponPrice\":0.02D,\"updatePrice\":-0.05D}";
        FastJsonRedisSerializer<Object> serializer = new FastJsonRedisSerializer<>(Object.class);
        PriceDetailDTO price = (PriceDetailDTO) serializer.deserialize(historical.getBytes(StandardCharsets.UTF_8));
        assertThat(price.getGoodsPrice()).isEqualByComparingTo("0.29");
        assertThat(price.getFreightPrice()).isEqualByComparingTo("0.10");
        assertThat(price.getDiscountPrice()).isEqualByComparingTo("0.01");
        assertThat(price.getCouponPrice()).isEqualByComparingTo("0.02");
        assertThat(price.getUpdatePrice()).isEqualByComparingTo("-0.05");
        assertThat(price.getFlowPrice()).isEqualByComparingTo("0.31");
        assertThat(price.getOriginalPrice()).isEqualByComparingTo("0.31");
    }

    /**
     * 汇总不同佣金比例的下级明细时累加已算金额，不用一个汇总比例重算佣金。
     */
    @Test
    void aggregatesComputedCommissionsWithoutRepricing() {
        PriceDetailDTO first = new PriceDetailDTO();
        first.setGoodsPrice(new BigDecimal("100.00"));
        first.setPlatFormCommissionPoint(10D);
        PriceDetailDTO second = new PriceDetailDTO();
        second.setGoodsPrice(new BigDecimal("100.00"));
        second.setPlatFormCommissionPoint(20D);
        PriceDetailDTO total = new PriceDetailDTO();
        total.accumulationPriceDTO(List.of(first, second));
        assertThat(total.getGoodsPrice()).isEqualByComparingTo("200.00");
        assertThat(total.getFlowPrice()).isEqualByComparingTo("200.00");
        assertThat(total.getPlatFormCommission()).isEqualByComparingTo("30.00");
        assertThat(total.getBillPrice()).isEqualByComparingTo("170.00");
    }

    /**
     * 保留旧平台券两个setter的不同公式以及零比例保留旧值的行为，类型迁移不修正规则。
     */
    @Test
    void preservesLegacyPlatformCouponSetterRules() {
        PriceDetailDTO price = new PriceDetailDTO();
        price.setSiteCouponPoint(20D);
        price.setSiteCouponPrice(new BigDecimal("10.00"));
        assertThat(price.getSiteCouponCommission()).isEqualByComparingTo("200.00");
        price.setSiteCouponPoint(20D);
        assertThat(price.getSiteCouponCommission()).isEqualByComparingTo("2.00");
        price.setSiteCouponPoint(0D);
        assertThat(price.getSiteCouponCommission()).isEqualByComparingTo("2.00");
    }

    /**
     * 特殊结算正值优先，清零后恢复普通结算；负改价保留符号，公开非正金额仍读取为0。
     */
    @Test
    void preservesSettlementOverrideAndNonPositiveReadRules() {
        PriceDetailDTO price = new PriceDetailDTO();
        price.setGoodsPrice(new BigDecimal("100.00"));
        price.setPlatFormCommissionPoint(10D);
        price.setSettlementPrice(new BigDecimal("7.00"));
        assertThat(price.getBillPrice()).isEqualByComparingTo("7.00");
        price.setSettlementPrice(BigDecimal.ZERO);
        assertThat(price.getBillPrice()).isEqualByComparingTo("90.00");
        price.setUpdatePrice(new BigDecimal("-101.00"));
        assertThat(price.getUpdatePrice()).isEqualByComparingTo("-101.00");
        assertThat(price.getFlowPrice()).isZero();
        assertThat(price.getBillPrice()).isZero();
    }

    /**
     * 普通订单构造器可复制十进制价格，实体字段与JSON快照在正常业务金额范围内保持一致。
     */
    @Test
    void createsOrderAndItemFromDecimalPrice() {
        GoodsSku goods = new GoodsSku();
        goods.setId("sku");
        goods.setStoreId("store");
        goods.setCategoryPath("root,leaf");
        goods.setGoodsType("PHYSICAL_GOODS");
        goods.setPrice(new BigDecimal("19.99"));
        CartSkuVO sku = new CartSkuVO(goods);
        sku.setNum(1);
        sku.setSubTotal(new BigDecimal("19.99"));
        sku.getPriceDetailDTO().setGoodsPrice(new BigDecimal("19.99"));
        sku.getPriceDetailDTO().setFreightPrice(new BigDecimal("0.10"));
        sku.getPriceDetailDTO().setCouponPrice(new BigDecimal("0.01"));
        CartVO cart = new CartVO();
        cart.setStoreId("store");
        cart.setSn("order");
        cart.setSkuList(List.of(sku));
        cart.setPriceDetailDTO(sku.getPriceDetailDTO());
        TradeDTO trade = new TradeDTO(CartTypeEnum.CART);
        trade.setSn("trade");
        trade.setSkuList(List.of(sku));
        trade.setCartList(List.of(cart));
        trade.setPriceDetailDTO(sku.getPriceDetailDTO());

        Order order = new Order(cart, trade);
        OrderItem item = new OrderItem(sku, cart, trade);
        Trade persistedTrade = new Trade(trade);

        assertThat(order.getFlowPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(20.08D));
        assertThat(order.getFreightPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(0.10D));
        assertThat(item.getFlowPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(20.08D));
        assertThat(persistedTrade.getFlowPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(20.08D));
        assertThat(persistedTrade.getGoodsPrice()).isEqualByComparingTo(java.math.BigDecimal.valueOf(19.99D));
        assertThat(order.getPriceDetailDTO().getFlowPrice()).isEqualByComparingTo("20.08");
        assertThat(item.getPriceDetailDTO().getFlowPrice()).isEqualByComparingTo("20.08");
        assertThat(JSON.parseObject(item.getPriceDetail()).getBigDecimal("flowPrice")).isEqualByComparingTo("20.08");
    }
}
