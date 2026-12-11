package cn.lili.modules.order.order;

import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.vos.ExchangeVO;
import cn.lili.modules.goods.service.CardKeyService;
import cn.lili.modules.member.entity.dos.MemberAddress;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.DeliveryMethodEnum;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.cart.render.impl.SkuFreightRender;
import cn.lili.modules.order.order.entity.dos.OrderComplaint;
import cn.lili.modules.order.order.entity.dos.Receipt;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.order.order.entity.dto.ReceiptDTO;
import cn.lili.modules.order.order.entity.vo.OrderItemVO;
import cn.lili.modules.order.order.entity.vo.OrderSimpleVO;
import cn.lili.modules.store.entity.dos.FreightTemplateChild;
import cn.lili.modules.store.entity.enums.FreightTemplateEnum;
import cn.lili.modules.store.entity.vos.FreightTemplateVO;
import cn.lili.modules.store.service.FreightTemplateService;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.math.BigDecimal;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.when;

/**
 * 订单扩展单据与运费模板十进制精度测试
 * 覆盖运费模板计算与分摊尾差归集、订单投诉、发票单据、子订单视图及兑换金额的纯 BigDecimal 精度验证
 *
 * @author Bulbasaur
 * @since 2026-11-26
 */
@ExtendWith(MockitoExtension.class)
class OrderDocumentAndFreightDecimalTest {

    @Mock
    private FreightTemplateService freightTemplateService;

    @Mock
    private CardKeyService cardKeyService;

    @InjectMocks
    private SkuFreightRender skuFreightRender;

    /**
     * 验证按件计费运费模板计算与多 SKU 运费分摊尾差归集严格等于总运费。
     */
    @Test
    @DisplayName("测试按件运费计算与多SKU分摊尾差归集")
    void testSkuFreightRenderByNumWithTailAllocation() {
        FreightTemplateVO templateVO = new FreightTemplateVO();
        templateVO.setId("FT_NUM");
        templateVO.setPricingMethod(FreightTemplateEnum.NUM.name());

        FreightTemplateChild child = new FreightTemplateChild();
        child.setAreaId("110000,110100");
        child.setFirstCompany(1D);
        child.setFirstPrice(new BigDecimal("8.50"));
        child.setContinuedCompany(2D);
        child.setContinuedPrice(new BigDecimal("3.30"));
        templateVO.setFreightTemplateChildList(List.of(child));

        when(freightTemplateService.getFreightTemplate("FT_NUM")).thenReturn(templateVO);

        CartSkuVO sku1 = buildCartSku("SKU_1", "FT_NUM", 1, 0.5D);
        CartSkuVO sku2 = buildCartSku("SKU_2", "FT_NUM", 1, 0.5D);
        CartSkuVO sku3 = buildCartSku("SKU_3", "FT_NUM", 1, 0.5D);

        TradeDTO tradeDTO = buildTradeDTO(List.of(sku1, sku2, sku3));
        skuFreightRender.render(tradeDTO);

        // 总件数 3 件：首件 1 件 8.50 + 续 2 件（1 续件单位）3.30 = 11.80
        // 3 个 SKU 各 1 件：11.80 / 3 = 3.93, 3.93, 尾差归集 3.94
        assertEquals(new BigDecimal("3.93"), sku1.getPriceDetailDTO().getFreightPrice());
        assertEquals(new BigDecimal("3.93"), sku2.getPriceDetailDTO().getFreightPrice());
        assertEquals(new BigDecimal("3.94"), sku3.getPriceDetailDTO().getFreightPrice());
        assertEquals(new BigDecimal("11.80"), CurrencyUtil.addMoney(
                sku1.getPriceDetailDTO().getFreightPrice(),
                sku2.getPriceDetailDTO().getFreightPrice(),
                sku3.getPriceDetailDTO().getFreightPrice()));
    }

    /**
     * 验证按重计费运费模板向上取整续重单位及按重量占比分摊精度。
     */
    @Test
    @DisplayName("测试按重运费计算与按重分摊")
    void testSkuFreightRenderByWeight() {
        FreightTemplateVO templateVO = new FreightTemplateVO();
        templateVO.setId("FT_WEIGHT");
        templateVO.setPricingMethod(FreightTemplateEnum.WEIGHT.name());

        FreightTemplateChild child = new FreightTemplateChild();
        child.setAreaId("310000,310100");
        child.setFirstCompany(1.0D);
        child.setFirstPrice(new BigDecimal("10.00"));
        child.setContinuedCompany(1.0D);
        child.setContinuedPrice(new BigDecimal("4.55"));
        templateVO.setFreightTemplateChildList(List.of(child));

        when(freightTemplateService.getFreightTemplate("FT_WEIGHT")).thenReturn(templateVO);

        CartSkuVO sku1 = buildCartSku("SKU_W1", "FT_WEIGHT", 1, 1.0D);
        CartSkuVO sku2 = buildCartSku("SKU_W2", "FT_WEIGHT", 1, 1.5D);

        TradeDTO tradeDTO = buildTradeDTO(List.of(sku1, sku2));
        tradeDTO.getMemberAddress().setConsigneeAddressIdPath("310000,310100,310101");
        skuFreightRender.render(tradeDTO);

        // 总重 2.5kg：首重 1.0kg 10.00 + 续重 1.5kg 向上取整 2 单位 * 4.55 = 19.10
        // sku1 占比 1.0/2.5 = 0.4 -> 7.64；sku2 承接尾差 -> 11.46
        assertEquals(new BigDecimal("7.64"), sku1.getPriceDetailDTO().getFreightPrice());
        assertEquals(new BigDecimal("11.46"), sku2.getPriceDetailDTO().getFreightPrice());
        assertEquals(new BigDecimal("19.10"), CurrencyUtil.addMoney(
                sku1.getPriceDetailDTO().getFreightPrice(),
                sku2.getPriceDetailDTO().getFreightPrice()));
    }

    /**
     * 验证 OrderSimpleVO 解析逗号分隔的商品价格、退款状态、退款金额与退货数量字段。
     */
    @Test
    @DisplayName("测试订单简略VO子项价格与退款退货信息解析")
    void testOrderSimpleVOItemGoodsPriceParsing() {
        OrderSimpleVO simpleVO = new OrderSimpleVO();
        simpleVO.setGroupGoodsId("G1,G2");
        simpleVO.setGroupGoodsPrice("19.99,0.01");
        simpleVO.setGroupIsRefund("ALL_REFUND,NO_REFUND");
        simpleVO.setGroupRefundPrice("19.99,0");
        simpleVO.setGroupReturnGoodsNumber("2,0");

        List<OrderItemVO> items = simpleVO.getOrderItems();
        assertEquals(2, items.size());
        assertEquals(new BigDecimal("19.99"), items.get(0).getGoodsPrice());
        assertEquals(new BigDecimal("0.01"), items.get(1).getGoodsPrice());
        assertEquals("ALL_REFUND", items.get(0).getIsRefund());
        assertEquals("19.99", items.get(0).getRefundPrice());
        assertEquals(2, items.get(0).getReturnGoodsNumber());
        assertEquals("NO_REFUND", items.get(1).getIsRefund());
        assertEquals("0", items.get(1).getRefundPrice());
        assertEquals(0, items.get(1).getReturnGoodsNumber());
        assertEquals(new BigDecimal("20.00"),
                CurrencyUtil.addMoney(items.get(0).getGoodsPrice(), items.get(1).getGoodsPrice()));
    }

    /**
     * 验证订单投诉、发票单据、发票子项与积分兑换视图的十进制金额存取。
     */
    @Test
    @DisplayName("测试投诉、发票与兑换VO十进制金额精度")
    void testComplaintReceiptAndExchangeVOPrecision() {
        OrderComplaint complaint = new OrderComplaint();
        complaint.setGoodsPrice(new BigDecimal("299.90"));
        complaint.setFreightPrice(new BigDecimal("12.00"));
        complaint.setOrderPrice(new BigDecimal("311.90"));

        assertEquals(complaint.getOrderPrice(),
                CurrencyUtil.addMoney(complaint.getGoodsPrice(), complaint.getFreightPrice()));

        Receipt receipt = new Receipt();
        receipt.setReceiptPrice(new BigDecimal("588.88"));
        assertEquals(new BigDecimal("588.88"), receipt.getReceiptPrice());

        ReceiptDTO receiptDTO = new ReceiptDTO();
        receiptDTO.setNum(3);
        receiptDTO.setGoodPrice(new BigDecimal("33.33"));
        receiptDTO.setSubtotal(new BigDecimal("99.99"));
        assertEquals(new BigDecimal("99.99"), receiptDTO.getSubtotal());

        ExchangeVO exchangeVO = new ExchangeVO();
        exchangeVO.setEnableExchange(1);
        exchangeVO.setExchangeMoney(new BigDecimal("9.90"));
        exchangeVO.setExchangePoint(500);
        assertEquals(new BigDecimal("9.90"), exchangeVO.getExchangeMoney());
    }

    private CartSkuVO buildCartSku(String skuId, String freightTemplateId, int num, double weight) {
        GoodsSku goodsSku = new GoodsSku();
        goodsSku.setId(skuId);
        goodsSku.setFreightTemplateId(freightTemplateId);
        goodsSku.setWeight(weight);

        CartSkuVO cartSkuVO = new CartSkuVO();
        cartSkuVO.setGoodsSku(goodsSku);
        cartSkuVO.setNum(num);
        cartSkuVO.setChecked(true);
        cartSkuVO.setIsFreeFreight(false);
        cartSkuVO.setPriceDetailDTO(new PriceDetailDTO());
        return cartSkuVO;
    }

    private TradeDTO buildTradeDTO(List<CartSkuVO> skus) {
        TradeDTO tradeDTO = new TradeDTO();
        tradeDTO.setCartList(List.of());
        CartVO cartVO = new CartVO();
        cartVO.setDeliveryMethod(DeliveryMethodEnum.LOGISTICS.name());
        cartVO.setSkuList(skus);
        tradeDTO.setCartList(List.of(cartVO));
        tradeDTO.setSkuList(skus);

        MemberAddress address = new MemberAddress();
        address.setConsigneeAddressIdPath("110000,110100,110101");
        tradeDTO.setMemberAddress(address);
        return tradeDTO;
    }
}
