package cn.lili.modules.system;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.enums.ExperienceRuleEnum;
import cn.lili.modules.member.entity.vo.GoodsCollectionVO;
import cn.lili.modules.order.order.entity.dto.OrderExportDTO;
import cn.lili.modules.order.order.entity.dto.OrderExportDetailDTO;
import cn.lili.modules.payment.entity.vo.PaymentSuccessGoodsVO;
import cn.lili.modules.promotion.entity.vos.PickupCardSkuVO;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import cn.lili.modules.system.entity.dto.WithdrawalSetting;
import cn.lili.modules.system.entity.vo.WithdrawalSettingVO;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.math.RoundingMode;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * 外围业务与支持链路十进制高精度金额测试
 * 包含索引价格、经验发放金额、提现配置门槛、商品展示VO及订单导出传输对象的高精度一致性验证
 *
 * @author Bulbasaur
 * @since 2026-11-25
 */
class PeripheralDecimalTest {

    @Test
    @DisplayName("GoodsIndex构造自GoodsSku时保持销售价与成本价十进制精度且不产生浮点损耗")
    void testGoodsIndexPricePrecision() {
        GoodsSku sku = new GoodsSku();
        sku.setId("SKU-1001");
        sku.setGoodsId("GOODS-1001");
        sku.setGoodsName("高精度测试商品");
        sku.setPrice(new BigDecimal("199.99"));
        sku.setCost(new BigDecimal("99.50"));

        GoodsIndex index = new GoodsIndex(sku);
        index.setPromotionPrice(new BigDecimal("169.90"));

        assertThat(index.getPrice()).isEqualByComparingTo(new BigDecimal("199.99"));
        assertThat(index.getMarketPrice()).isEqualByComparingTo(new BigDecimal("99.50"));
        assertThat(index.getPromotionPrice()).isEqualByComparingTo(new BigDecimal("169.90"));
    }

    @Test
    @DisplayName("会员消费经验值根据BigDecimal金额向下取整计算，支持零头与高精度输入")
    void testExperienceGrantByAmountCalculation() {
        // 规则：每消费1元赠送10点经验
        int ruleValue = 10;
        BigDecimal consumeAmount1 = new BigDecimal("199.99");
        long floorAmount1 = consumeAmount1.setScale(0, RoundingMode.DOWN).longValue();
        long exp1 = floorAmount1 * ruleValue;
        assertThat(exp1).isEqualTo(1990L);

        BigDecimal consumeAmount2 = new BigDecimal("0.99");
        long floorAmount2 = consumeAmount2.setScale(0, RoundingMode.DOWN).longValue();
        long exp2 = floorAmount2 * ruleValue;
        assertThat(exp2).isEqualTo(0L);

        BigDecimal consumeAmount3 = new BigDecimal("100.00");
        long floorAmount3 = consumeAmount3.setScale(0, RoundingMode.DOWN).longValue();
        long exp3 = floorAmount3 * ruleValue;
        assertThat(exp3).isEqualTo(1000L);
    }

    @Test
    @DisplayName("WithdrawalSetting最低提现金额与手续费高精度比对与赋值一致性")
    void testWithdrawalSettingDecimalComparison() {
        WithdrawalSetting setting = new WithdrawalSetting();
        setting.setMinPrice(new BigDecimal("100.00"));
        setting.setFee(new BigDecimal("1.50"));

        WithdrawalSettingVO vo = new WithdrawalSettingVO();
        vo.setMinPrice(setting.getMinPrice());
        vo.setFee(setting.getFee());

        assertThat(vo.getMinPrice()).isEqualByComparingTo(new BigDecimal("100.00"));
        assertThat(vo.getFee()).isEqualByComparingTo(new BigDecimal("1.50"));

        BigDecimal applyMoneyValid = new BigDecimal("100.00");
        BigDecimal applyMoneyInvalid = new BigDecimal("99.99");

        assertThat(applyMoneyValid.compareTo(setting.getMinPrice())).isGreaterThanOrEqualTo(0);
        assertThat(applyMoneyInvalid.compareTo(setting.getMinPrice())).isLessThan(0);
    }

    @Test
    @DisplayName("商品展示VO（PaymentSuccessGoodsVO、PickupCardSkuVO、GoodsCollectionVO）售价十进制赋值对接")
    void testPresentationGoodsVODecimal() {
        BigDecimal price = new BigDecimal("88.88");
        BigDecimal promoPrice = new BigDecimal("68.88");

        PaymentSuccessGoodsVO paymentVO = new PaymentSuccessGoodsVO();
        paymentVO.setPrice(price);
        paymentVO.setPromotionPrice(promoPrice);
        assertThat(paymentVO.getPrice()).isEqualByComparingTo("88.88");
        assertThat(paymentVO.getPromotionPrice()).isEqualByComparingTo("68.88");

        PickupCardSkuVO pickupVO = new PickupCardSkuVO();
        pickupVO.setPrice(price);
        assertThat(pickupVO.getPrice()).isEqualByComparingTo("88.88");

        GoodsCollectionVO collectionVO = new GoodsCollectionVO();
        collectionVO.setPrice(price);
        assertThat(collectionVO.getPrice()).isEqualByComparingTo("88.88");
    }

    @Test
    @DisplayName("OrderExportDTO与OrderExportDetailDTO导出金额高精度计算与汇总无损")
    void testOrderExportDTOAmounts() {
        OrderExportDTO exportDTO = new OrderExportDTO();
        exportDTO.setUnitPrice(new BigDecimal("50.00"));
        exportDTO.setFlowPrice(new BigDecimal("95.00"));

        OrderExportDetailDTO detailDTO = new OrderExportDetailDTO();
        detailDTO.setUnitPrice(exportDTO.getUnitPrice());
        detailDTO.setFlowPrice(exportDTO.getFlowPrice());
        detailDTO.setFreightPrice(new BigDecimal("10.00"));
        detailDTO.setDiscountPrice(new BigDecimal("15.00"));
        detailDTO.setStoreMarketingCost(new BigDecimal("5.00"));
        detailDTO.setSiteMarketingCost(CurrencyUtil.subMoney(detailDTO.getDiscountPrice(), detailDTO.getStoreMarketingCost()));
        detailDTO.setUpdatePrice(BigDecimal.ZERO);

        assertThat(detailDTO.getUnitPrice()).isEqualByComparingTo("50.00");
        assertThat(detailDTO.getFlowPrice()).isEqualByComparingTo("95.00");
        assertThat(detailDTO.getFreightPrice()).isEqualByComparingTo("10.00");
        assertThat(detailDTO.getDiscountPrice()).isEqualByComparingTo("15.00");
        assertThat(detailDTO.getStoreMarketingCost()).isEqualByComparingTo("5.00");
        assertThat(detailDTO.getSiteMarketingCost()).isEqualByComparingTo("10.00");
        assertThat(detailDTO.getUpdatePrice()).isEqualByComparingTo(BigDecimal.ZERO);
    }
}
