package cn.lili.modules.promotion.entity;

import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.promotion.entity.dos.KanjiaActivity;
import cn.lili.modules.promotion.entity.dos.KanjiaActivityGoods;
import cn.lili.modules.promotion.entity.dos.KanjiaActivityLog;
import cn.lili.modules.promotion.entity.dos.PointsGoods;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dos.SeckillApply;
import cn.lili.modules.promotion.entity.vos.SeckillGoodsVO;
import cn.lili.modules.promotion.entity.vos.kanjia.KanjiaActivityGoodsVO;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 促销商品（PromotionGoods）及秒杀、砍价、积分专项营销实体十进制高精度金额测试
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class PromotionGoodsDecimalTest {

    @Test
    @DisplayName("PromotionGoods由GoodsSku构造时保持十进制原价且金额不损耗")
    void testPromotionGoodsFromGoodsSku() {
        GoodsSku sku = new GoodsSku();
        sku.setId("SKU-100");
        sku.setGoodsId("GOODS-1");
        sku.setGoodsName("高精度营销商品");
        sku.setPrice(new BigDecimal("199.99"));

        PromotionGoods promotionGoods = new PromotionGoods(sku);
        assertThat(promotionGoods.getSkuId()).isEqualTo("SKU-100");
        assertThat(promotionGoods.getOriginalPrice()).isEqualByComparingTo(new BigDecimal("199.99"));

        promotionGoods.setPrice(new BigDecimal("99.90"));
        assertThat(promotionGoods.getPrice()).isEqualByComparingTo(new BigDecimal("99.90"));
    }

    @Test
    @DisplayName("SeckillApply与SeckillGoodsVO十进制价格与原价验证")
    void testSeckillApplyAndVO() {
        SeckillApply apply = new SeckillApply();
        apply.setSkuId("SKU-SEC");
        apply.setPrice(new BigDecimal("9.90"));
        apply.setOriginalPrice(new BigDecimal("59.00"));
        apply.setQuantity(100);

        assertThat(apply.getPrice()).isEqualByComparingTo(new BigDecimal("9.90"));
        assertThat(apply.getOriginalPrice()).isEqualByComparingTo(new BigDecimal("59.00"));

        SeckillGoodsVO goodsVO = new SeckillGoodsVO();
        goodsVO.setPrice(apply.getPrice());
        goodsVO.setOriginalPrice(apply.getOriginalPrice());
        assertThat(goodsVO.getPrice()).isEqualByComparingTo(new BigDecimal("9.90"));
        assertThat(goodsVO.getOriginalPrice()).isEqualByComparingTo(new BigDecimal("59.00"));
    }

    @Test
    @DisplayName("PointsGoods十进制结算价与原价验证")
    void testPointsGoodsDecimal() {
        PointsGoods pointsGoods = new PointsGoods();
        pointsGoods.setGoodsId("G-PTS");
        pointsGoods.setSkuId("SKU-PTS");
        pointsGoods.setOriginalPrice(new BigDecimal("88.00"));
        pointsGoods.setSettlementPrice(new BigDecimal("50.00"));
        pointsGoods.setPoints(1000L);

        assertThat(pointsGoods.getOriginalPrice()).isEqualByComparingTo(new BigDecimal("88.00"));
        assertThat(pointsGoods.getSettlementPrice()).isEqualByComparingTo(new BigDecimal("50.00"));
    }

    @Test
    @DisplayName("KanjiaActivity与KanjiaActivityGoods高精度砍价金额链验证")
    void testKanjiaActivityAndGoods() {
        KanjiaActivityGoods goods = new KanjiaActivityGoods();
        goods.setOriginalPrice(new BigDecimal("299.00"));
        goods.setPurchasePrice(new BigDecimal("99.00"));
        goods.setSettlementPrice(new BigDecimal("150.00"));
        goods.setLowestPrice(new BigDecimal("1.00"));
        goods.setHighestPrice(new BigDecimal("10.00"));

        assertThat(goods.getOriginalPrice()).isEqualByComparingTo(new BigDecimal("299.00"));
        assertThat(goods.getPurchasePrice()).isEqualByComparingTo(new BigDecimal("99.00"));
        assertThat(goods.getSettlementPrice()).isEqualByComparingTo(new BigDecimal("150.00"));

        KanjiaActivity activity = new KanjiaActivity();
        activity.setSurplusPrice(new BigDecimal("299.00"));
        activity.setPurchasePrice(new BigDecimal("99.00"));

        KanjiaActivityLog log = new KanjiaActivityLog();
        log.setKanjiaPrice(new BigDecimal("5.50"));
        log.setSurplusPrice(activity.getSurplusPrice().subtract(log.getKanjiaPrice()));

        assertThat(log.getKanjiaPrice()).isEqualByComparingTo(new BigDecimal("5.50"));
        assertThat(log.getSurplusPrice()).isEqualByComparingTo(new BigDecimal("293.50"));

        KanjiaActivityGoodsVO vo = new KanjiaActivityGoodsVO();
        vo.setPurchasePrice(new BigDecimal("99.00"));
        assertThat(vo.getPurchasePrice()).isEqualByComparingTo(new BigDecimal("99.00"));
    }
}
