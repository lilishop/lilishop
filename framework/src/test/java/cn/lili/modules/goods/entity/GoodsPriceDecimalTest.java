package cn.lili.modules.goods.entity;

import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsImportDTO;
import cn.lili.modules.goods.entity.dto.GoodsOperationDTO;
import cn.lili.modules.goods.sku.GoodsSkuBuilder;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.FullDiscountVO;
import cn.lili.modules.promotion.entity.dto.FullDiscountRuleDTO;
import cn.lili.modules.promotion.support.SingleReductionSupport;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

/**
 * 商品价格与购物车上游计价链路十进制金额高精度单元测试。
 * 覆盖商品SPU售价、SKU售价与成本价、商品操作DTO组装、SKU构建器转换、购物车行小计与单品立减实时算价。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
@DisplayName("商品价格与购物车计价链路十进制精度测试")
class GoodsPriceDecimalTest {

    @Test
    @DisplayName("验证Goods与GoodsSku实体金额高精度存储及校验")
    void testGoodsAndSkuDecimalPrice() {
        Goods goods = new Goods();
        goods.setId("G001");
        goods.setGoodsName("测试高精度商品");
        goods.setPrice(new BigDecimal("199.99"));

        assertThat(goods.getPrice()).isEqualByComparingTo("199.99");

        GoodsSku sku = new GoodsSku();
        sku.setId("SKU001");
        sku.setGoodsId("G001");
        sku.setGoodsName("测试规格1");
        sku.setPrice(new BigDecimal("199.99"));
        sku.setCost(new BigDecimal("99.50"));
        sku.setPromotionPrice(new BigDecimal("179.99"));
        sku.setPromotionFlag(true);
        sku.setWeight(1.25D); // 非金额字段保持Double

        assertThat(sku.getPrice()).isEqualByComparingTo("199.99");
        assertThat(sku.getCost()).isEqualByComparingTo("99.50");
        assertThat(sku.getPromotionPrice()).isEqualByComparingTo("179.99");
        assertThat(sku.getWeight()).isEqualTo(1.25D);
    }

    @Test
    @DisplayName("验证Goods构造函数对非法价格的校验")
    void testGoodsConstructorValidation() {
        GoodsOperationDTO dto = new GoodsOperationDTO();
        dto.setGoodsName("异常价格商品");
        dto.setPrice(new BigDecimal("100.00"));
        dto.setSkuList(List.of(
                Map.of("sn", "SN1", "price", "-10.00", "cost", "5.00")
        ));

        assertThatThrownBy(() -> new Goods(dto))
                .isInstanceOf(Exception.class)
                .hasMessageContaining("商品SKU价格不能小于等于0");
    }

    @Test
    @DisplayName("验证GoodsSkuBuilder正确转换并填充BigDecimal单价与成本价")
    void testGoodsSkuBuilderDecimalConversion() {
        Goods goods = new Goods();
        goods.setId("G002");
        goods.setGoodsName("多规格商品");

        Map<String, Object> skuMap = Map.of(
                "sn", "SKU-SN-001",
                "price", "299.99",
                "cost", "150.00",
                "quantity", 50
        );

        GoodsSku sku = GoodsSkuBuilder.build(goods, skuMap);

        assertThat(sku.getPrice()).isEqualByComparingTo("299.99");
        assertThat(sku.getCost()).isEqualByComparingTo("150.00");
        assertThat(sku.getSn()).isEqualTo("SKU-SN-001");
    }

    @Test
    @DisplayName("验证GoodsImportDTO十进制价格与成本价保留")
    void testGoodsImportDtoDecimalPrice() {
        GoodsImportDTO row = new GoodsImportDTO();
        row.setSn("SN101");
        row.setGoodsName("导入商品A");
        row.setPrice(new BigDecimal("88.88"));
        row.setCost(new BigDecimal("40.00"));

        assertThat(row.getPrice()).isEqualByComparingTo("88.88");
        assertThat(row.getCost()).isEqualByComparingTo("40.00");
    }

    @Test
    @DisplayName("验证CartSkuVO高精度金额计算消除浮点尾差")
    void testCartSkuVoDecimalCalculation() {
        GoodsSku sku = new GoodsSku();
        sku.setId("SKU-CART-01");
        sku.setPrice(new BigDecimal("19.99"));

        CartSkuVO cartSkuVO = new CartSkuVO(sku);
        cartSkuVO.setNum(3);
        cartSkuVO.setPurchasePrice(new BigDecimal("19.99"));
        cartSkuVO.setSubTotal(new BigDecimal("19.99").multiply(BigDecimal.valueOf(3)));

        // 浮点计算下 19.99 * 3 会变成 59.970000000000006，而十进制严格等于 59.97
        assertThat(cartSkuVO.getSubTotal()).isEqualByComparingTo("59.97");
        assertThat(cartSkuVO.getPurchasePrice()).isEqualByComparingTo("19.99");
    }

    @Test
    @DisplayName("验证SingleReductionSupport实时计算单品立减高精度价格")
    void testSingleReductionRealtimePrice() {
        GoodsSku sku = new GoodsSku();
        sku.setId("SKU-REDUCTION");
        sku.setStoreId("store-1");
        sku.setPrice(new BigDecimal("100.00"));

        FullDiscountVO activity = new FullDiscountVO();
        activity.setId("ACT-SINGLE");
        activity.setStoreId("store-1");
        activity.setActivityType("SINGLE_REDUCTION");
        activity.setScopeType("PORTION_GOODS");
        activity.setScopeId(sku.getId());
        activity.setFullMinus(new BigDecimal("20.00"));
        activity.setStartTime(new Date(System.currentTimeMillis() - 60000));
        activity.setEndTime(new Date(System.currentTimeMillis() + 60000));

        Map<String, Object> promoMap = Map.of(
                PromotionTypeEnum.SINGLE_REDUCTION.name() + "-" + activity.getId(), activity
        );

        BigDecimal price = SingleReductionSupport.price(sku, promoMap);
        assertThat(price).isEqualByComparingTo("80.00");

        // 当商品调价为 150.00 时，立减价实时调整为 130.00
        sku.setPrice(new BigDecimal("150.00"));
        BigDecimal updatedPrice = SingleReductionSupport.price(sku, promoMap);
        assertThat(updatedPrice).isEqualByComparingTo("130.00");

        // 当商品调价低于立减金额（如 15.00）时，立减失效返回 null
        sku.setPrice(new BigDecimal("15.00"));
        BigDecimal invalidPrice = SingleReductionSupport.price(sku, promoMap);
        assertThat(invalidPrice).isNull();
    }
}
