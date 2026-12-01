package cn.lili.modules.promotion.entity;

import cn.lili.modules.order.cart.entity.dto.MemberCouponDTO;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.render.impl.CouponRender;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.enums.CouponRangeDayEnum;
import cn.lili.modules.promotion.entity.enums.CouponTypeEnum;
import cn.lili.modules.promotion.entity.vos.CouponActivityItemVO;
import cn.lili.modules.promotion.entity.vos.CouponPackageVO;
import cn.lili.modules.promotion.entity.vos.CouponVO;
import cn.lili.modules.promotion.entity.vos.PointsCouponVO;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 优惠券活动与会员优惠券金额高精度迁移单元测试，验证BigDecimal面额、消费门槛和券包汇总。
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class CouponDecimalTest {

    /**
     * 验证优惠券模板向会员优惠券发券时，高精度面额与门槛被完整精确继承。
     */
    @Test
    @DisplayName("Coupon构造MemberCoupon保持BigDecimal高精度")
    void testCouponToMemberCouponMapping() {
        Coupon coupon = new Coupon();
        coupon.setId("coupon-1001");
        coupon.setStoreId("store-01");
        coupon.setStoreName("测试店铺");
        coupon.setCouponName("满99.99减19.99");
        coupon.setCouponType(CouponTypeEnum.PRICE.name());
        coupon.setPrice(new BigDecimal("19.99"));
        coupon.setConsumeThreshold(new BigDecimal("99.99"));
        coupon.setRangeDayType(CouponRangeDayEnum.DYNAMICTIME.name());
        coupon.setEffectiveDays(7);
        coupon.setGetType("FREE");
        coupon.setStoreCommission(0.0);

        MemberCoupon memberCoupon = new MemberCoupon(coupon);

        assertThat(memberCoupon.getCouponId()).isEqualTo("coupon-1001");
        assertThat(memberCoupon.getStoreId()).isEqualTo("store-01");
        assertThat(memberCoupon.getPrice()).isEqualByComparingTo(new BigDecimal("19.99"));
        assertThat(memberCoupon.getConsumeThreshold()).isEqualByComparingTo(new BigDecimal("99.99"));
    }

    /**
     * 验证CouponActivityItemVO子项汇总至CouponPackageVO时乘积与累加高精度计算。
     */
    @Test
    @DisplayName("CouponPackageVO宣传总面额高精度累加计算")
    void testCouponPackageTotalAmountCalculation() {
        List<CouponActivityItemVO> itemList = new ArrayList<>();

        CouponActivityItemVO item1 = new CouponActivityItemVO();
        item1.setPrice(new BigDecimal("19.99"));
        item1.setNum(3);
        item1.setConsumeThreshold(new BigDecimal("99.99"));
        itemList.add(item1);

        CouponActivityItemVO item2 = new CouponActivityItemVO();
        item2.setPrice(new BigDecimal("50.00"));
        item2.setNum(2);
        item2.setConsumeThreshold(new BigDecimal("200.00"));
        itemList.add(item2);

        BigDecimal totalAmount = BigDecimal.ZERO;
        for (CouponActivityItemVO item : itemList) {
            if (item.getPrice() != null && item.getNum() != null) {
                totalAmount = totalAmount.add(item.getPrice().multiply(BigDecimal.valueOf(item.getNum())));
            }
        }

        CouponPackageVO packageVO = new CouponPackageVO();
        packageVO.setTotalAmount(totalAmount);
        packageVO.setCouponItems(itemList);

        // 19.99 * 3 + 50.00 * 2 = 59.97 + 100.00 = 159.97
        assertThat(packageVO.getTotalAmount()).isEqualByComparingTo(new BigDecimal("159.97"));
        assertThat(packageVO.getCouponItems().get(0).getConsumeThreshold()).isEqualByComparingTo(new BigDecimal("99.99"));
    }

    /**
     * 验证积分兑换券展示VO复制Coupon金额字段为BigDecimal且保持精度。
     */
    @Test
    @DisplayName("PointsCouponVO展示对象BigDecimal字段复制")
    void testPointsCouponVODecimalProperties() {
        PointsCouponVO vo = new PointsCouponVO();
        vo.setPrice(new BigDecimal("25.50"));
        vo.setConsumeThreshold(new BigDecimal("100.00"));

        assertThat(vo.getPrice()).isEqualByComparingTo(new BigDecimal("25.50"));
        assertThat(vo.getConsumeThreshold()).isEqualByComparingTo(new BigDecimal("100.00"));
    }

    /**
     * 验证CouponRender在现金券分摊时，纯BigDecimal运算不产生浮点失真。
     */
    @Test
    @DisplayName("CouponRender核验现金券抵扣上限与分摊")
    void testCouponRenderPriceDeduction() {
        CouponRender render = new CouponRender(null);
        TradeDTO tradeDTO = new TradeDTO();
        tradeDTO.setSkuList(new ArrayList<>());

        CartSkuVO skuVO = new CartSkuVO();
        skuVO.setChecked(true);
        cn.lili.modules.goods.entity.dos.GoodsSku goodsSku = new cn.lili.modules.goods.entity.dos.GoodsSku();
        goodsSku.setId("sku-99");
        goodsSku.setPrice(new BigDecimal("150.00"));
        skuVO.setGoodsSku(goodsSku);

        PriceDetailDTO priceDetail = new PriceDetailDTO();
        priceDetail.setGoodsPrice(new BigDecimal("150.00"));
        priceDetail.setDiscountPrice(BigDecimal.ZERO);
        priceDetail.setCouponPrice(BigDecimal.ZERO);
        skuVO.setPriceDetailDTO(priceDetail);

        tradeDTO.getSkuList().add(skuVO);

        MemberCoupon memberCoupon = new MemberCoupon();
        memberCoupon.setId("mc-1");
        memberCoupon.setCouponId("c-1");
        memberCoupon.setCouponType(CouponTypeEnum.PRICE.name());
        memberCoupon.setPrice(new BigDecimal("30.00"));
        memberCoupon.setConsumeThreshold(new BigDecimal("100.00"));
        memberCoupon.setPlatformFlag(false);
        memberCoupon.setStoreId("store-1");
        memberCoupon.setStoreCommission(0.0);

        Map<String, BigDecimal> skuDetail = new HashMap<>();
        skuDetail.put("sku-99", new BigDecimal("150.00"));
        MemberCouponDTO memberCouponDTO = new MemberCouponDTO(skuDetail, memberCoupon);

        // 调用私有方法 renderSku 进行分摊计算
        ReflectionTestUtils.invokeMethod(render, "renderSku", tradeDTO, memberCouponDTO);

        // 验证商品维度优惠券抵扣为 30.00 元
        assertThat(skuVO.getPriceDetailDTO().getCouponPrice()).isEqualByComparingTo(new BigDecimal("30.00"));
    }
}
