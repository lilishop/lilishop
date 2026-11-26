package cn.lili.test.promotion;

import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.enums.GoodsStatusEnum;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.search.CouponSearchParams;
import cn.lili.modules.promotion.entity.enums.CouponGetEnum;
import cn.lili.modules.promotion.entity.enums.CouponTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.entity.vos.CouponVO;
import cn.lili.modules.promotion.service.CouponService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.extern.slf4j.Slf4j;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.test.context.junit.jupiter.SpringExtension;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;

/**
 * @author paulG
 * @since 2020/10/29
 **/
@Slf4j
@ExtendWith(SpringExtension.class)
@SpringBootTest
class CouponTest {

    @Autowired
    private CouponService couponService;

    /**
     * 构造优惠券配置并执行新增流程。
     */
    @Test
    void addCoupon() {
        CouponVO couponVO = new CouponVO();
        couponVO.setCouponName("Coupon V" + couponVO.getId());
        couponVO.setCouponType(CouponTypeEnum.DISCOUNT.name());
        couponVO.setDescription(couponVO.getCouponName() + " are expensive");
        couponVO.setGetType(CouponGetEnum.FREE.name());
//       couponVO.setStoreId("0");
//       couponVO.setStoreName("platform");
        couponVO.setStoreId("131");
        couponVO.setStoreName("小米自营旗舰店");
        couponVO.setPublishNum(1000);
        couponVO.setCouponLimitNum(0);
        couponVO.setConsumeThreshold(new BigDecimal("500"));
//       couponVO.setPrice(200D);
        couponVO.setCouponDiscount(0.1D);

        couponVO.setScopeType(PromotionsScopeTypeEnum.PORTION_GOODS.name());
        couponVO.setScopeId("121");
        couponVO.setStartTime(cn.hutool.core.date.DateUtil.parse("2020-11-30 15:58:00"));
        couponVO.setEndTime(cn.hutool.core.date.DateUtil.parse("2020-12-30 23:50:00"));

        if (couponVO.getCouponType().equals(CouponTypeEnum.DISCOUNT.name())) {
            couponVO.setPromotionName(couponVO.getCouponDiscount() + "折券");
        } else {
            couponVO.setPromotionName(couponVO.getPrice() + "元券");
        }
        List<PromotionGoods> promotionGoodsList = new ArrayList<>();
//       GoodsSku sku121 = goodsSkuService.getGoodsSkuByIdFromCache("121");
        PromotionGoods promotionGoods = new PromotionGoods();
        promotionGoods.setPrice(BigDecimal.ZERO);
        promotionGoods.setLimitNum(0);
        promotionGoods.setNum(1000);
        promotionGoods.setStartTime(couponVO.getStartTime());
        promotionGoods.setEndTime(couponVO.getEndTime());
        promotionGoods.setTitle(couponVO.getPromotionName());
        promotionGoods.setPromotionId(couponVO.getId());
        promotionGoods.setQuantity(1000);
        promotionGoods.setPromotionType(PromotionTypeEnum.COUPON.name());
        promotionGoodsList.add(promotionGoods);
//
//       GoodsSku sku50112 = goodsSkuService.getGoodsSkuByIdFromCache("50112");
//       promotionGoods = new PromotionGoods(sku50112);
//       promotionGoods.setPrice(80000d);
//       promotionGoods.setLimitNum(0);
//       promotionGoods.setPromotionQuantity(1000);
//       promotionGoods.setNum(1000);
//       promotionGoods.setStartTime(couponVO.getStartTime());
//       promotionGoods.setEndTime(couponVO.getEndTime());
//       promotionGoods.setTitle(couponVO.getPromotionName());
//       promotionGoods.setPromotionStatus(couponVO.getPromotionStatus());
//       promotionGoodsList.add(promotionGoods);
//
        couponVO.setPromotionGoodsList(promotionGoodsList);
        Assertions.assertNotNull(couponService.savePromotions(couponVO));
    }

    /**
     * 更新指定优惠券的活动信息。
     */
    @Test
    void update() {
        CouponVO couponVO = new CouponVO();
        couponVO.setId("1326081397400297472");
        couponVO.setCouponName("Coupon V" + couponVO.getId());
        couponVO.setCouponType(CouponTypeEnum.DISCOUNT.name());
        couponVO.setDescription(couponVO.getId() + " is expensive");
        couponVO.setGetType(CouponGetEnum.FREE.name());
        couponVO.setStoreId("132");
        couponVO.setStoreName("联想自营旗舰店");
        couponVO.setStoreCommission(99.99D);
        couponVO.setPublishNum(1000);
        couponVO.setCouponLimitNum(0);
        couponVO.setCouponDiscount(10D);
        couponVO.setPrice(BigDecimal.ZERO);

        couponVO.setScopeType(PromotionsScopeTypeEnum.PORTION_GOODS.name());
        couponVO.setScopeId("134,133");
        couponVO.setStartTime(cn.hutool.core.date.DateUtil.parse("2020-11-10 17:01:00"));
        couponVO.setEndTime(cn.hutool.core.date.DateUtil.parse("2020-11-10 17:10:00"));

        if (couponVO.getCouponType().equals(CouponTypeEnum.DISCOUNT.name())) {
            couponVO.setPromotionName(couponVO.getCouponDiscount() + "折券");
        } else {
            couponVO.setPromotionName(couponVO.getPrice() + "元券");
        }

        List<PromotionGoods> promotionGoodsList = new ArrayList<>();
        PromotionGoods promotionGoods = new PromotionGoods();
        promotionGoods.setSkuId("134");
        promotionGoods.setGoodsName("联想(Lenovo)YOGA S740商务办公本 英特尔酷睿i5 14英寸超轻薄笔记本电脑(i5 16G 512G 独显 雷电3 WiFi6)灰");
        promotionGoods.setPrice(new BigDecimal("20000"));
        promotionGoods.setStoreId("132");
        promotionGoods.setStoreName("联想自营旗舰店");
        promotionGoods.setLimitNum(0);
        promotionGoods.setQuantity(1000);
        promotionGoods.setThumbnail("thumbnail");
        promotionGoods.setNum(1000);
        promotionGoods.setStartTime(couponVO.getStartTime());
        promotionGoods.setEndTime(couponVO.getEndTime());
        promotionGoods.setTitle(couponVO.getPromotionName());
        promotionGoodsList.add(promotionGoods);

        promotionGoods = new PromotionGoods();
        promotionGoods.setSkuId("133");
        promotionGoods.setGoodsName("联想(Lenovo)小新Pro13s“锦绣前程”故宫文创版13.3英寸轻薄笔记本电脑(I5 16G 512G 2.5K 100%sRGB)");
        promotionGoods.setPrice(new BigDecimal("100000"));
        promotionGoods.setStoreId("132");
        promotionGoods.setStoreName("联想自营旗舰店");
        promotionGoods.setLimitNum(0);
        promotionGoods.setQuantity(1000);
        promotionGoods.setThumbnail("thumbnail");
        promotionGoods.setNum(1000);
        promotionGoods.setStartTime(couponVO.getStartTime());
        promotionGoods.setEndTime(couponVO.getEndTime());
        promotionGoods.setTitle(couponVO.getPromotionName());
        promotionGoodsList.add(promotionGoods);

        couponVO.setPromotionGoodsList(promotionGoodsList);
        Assertions.assertTrue(couponService.updatePromotions(couponVO));
    }

    /**
     * 分页查询优惠券并检查返回结果。
     */
    @Test
    void search() {
        CouponSearchParams queryParam = new CouponSearchParams();
        queryParam.setStoreId("");
        PageVO pageVo = new PageVO();
        pageVo.setPageNumber(0);
        pageVo.setPageSize(10);
        IPage<Coupon> couponsByPage = couponService.pageFindAll(queryParam, pageVo);
        Assertions.assertNotNull(couponsByPage);
        couponsByPage.getRecords().forEach(coupon -> log.info("{}", coupon));
    }

    /**
     * 输出商品下架状态枚举，保留优惠券删除调用示例。
     */
    @Test
    void delete() {
//       Assertions.assertTrue(couponService.deleteCoupon("1326001296591577088"));
        GoodsStatusEnum goodsStatusEnum = GoodsStatusEnum.DOWN;
        log.info("name::  {}", goodsStatusEnum.name());
        log.info("description::  {}", goodsStatusEnum.description());
        Assertions.assertTrue(true);
    }


}
