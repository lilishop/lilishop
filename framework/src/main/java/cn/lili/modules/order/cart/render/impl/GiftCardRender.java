package cn.lili.modules.order.cart.render.impl;

import cn.hutool.core.collection.CollUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.RenderStepEnums;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.render.CartRenderStep;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.promotion.entity.dto.GiftCardCashDeductPreviewDTO;
import cn.lili.modules.promotion.entity.vos.GiftCardCashDeductPreviewVO;
import cn.lili.modules.promotion.service.GiftCardCashService;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.List;

/**
 * 购物车礼品卡抵扣渲染步骤（试算抵扣并将优惠分摊到SKU价格明细）
 * 礼品卡试算、商品基数、现金金额及分摊快照全程使用十进制。
 *
 * @author Bulbasaur
 * @since 2026-05-22
 */
@Service
@RequiredArgsConstructor
public class GiftCardRender implements CartRenderStep {

    /** 礼品卡现金抵扣服务 */
    private final GiftCardCashService giftCardCashService;

    @Override
    public RenderStepEnums step() {
        return RenderStepEnums.GIFT_CARD;
    }

    @Override
    public void render(TradeDTO tradeDTO) {
        // 基础空值保护：没有交易或价格容器时不处理。
        if (tradeDTO == null || tradeDTO.getPriceDetailDTO() == null) {
            return;
        }
        // 每次渲染都回填“当前会员可用礼品卡列表”，用于结算页直接展示。
        tradeDTO.setCanUseGiftCards(giftCardCashService.listAvailableMemberCards(tradeDTO.getMemberId()));
        // 清理上一次渲染残留，确保幂等
        clearSkuGiftCardPrice(tradeDTO);
        List<String> selectedIds = tradeDTO.getSelectedGiftCardIds();
        // 没有已选礼品卡时，统一清空礼品卡相关金额与明细，避免脏数据。
        if (CollUtil.isEmpty(selectedIds)) {
            resetGiftCardFields(tradeDTO, tradeDTO.getPriceDetailDTO().getFlowPrice());
            return;
        }
        // 基于“已勾选SKU当前金额”做礼品卡试算（此时尚未执行CART_PRICE汇总）。
        BigDecimal orderAmount = calculateOrderAmountBeforeCartSummary(tradeDTO);
        // 订单金额小于等于0时无需抵扣，直接清空礼品卡金额。
        if (orderAmount.compareTo(BigDecimal.ZERO) <= 0) {
            resetGiftCardFields(tradeDTO, BigDecimal.ZERO);
            return;
        }
        // 调用促销域礼品卡试算，得到本次总抵扣、现金差额和逐卡明细。
        GiftCardCashDeductPreviewDTO previewDTO = new GiftCardCashDeductPreviewDTO();
        previewDTO.setCredentialIds(selectedIds);
        previewDTO.setOrderAmount(orderAmount);
        GiftCardCashDeductPreviewVO preview = giftCardCashService.previewMemberCardDeduction(tradeDTO.getMemberId(), previewDTO);
        // 回填交易级结果，供下单与前端展示使用。
        tradeDTO.setGiftCardDeductTotal(preview.getGiftCardDeductAmount());
        tradeDTO.setCashPayTotal(preview.getCashPayAmount());
        tradeDTO.setGiftCardDeductItems(preview.getDeductItems());
        tradeDTO.getPriceDetailDTO().setGiftCardPrice(preview.getGiftCardDeductAmount());
        // 将交易级礼品卡抵扣按SKU金额比例分摊，保证订单项层面的金额可追踪。
        allocateGiftCardToSku(tradeDTO, preview.getGiftCardDeductAmount());
    }

    /**
     * 清空交易级礼品卡抵扣金额与明细，并回填应付现金总额。
     *
     * @param tradeDTO     交易上下文
     * @param cashPayTotal 应付现金总额，单位元
     */
    private void resetGiftCardFields(TradeDTO tradeDTO, BigDecimal cashPayTotal) {
        tradeDTO.setGiftCardDeductTotal(BigDecimal.ZERO.setScale(2, RoundingMode.HALF_UP));
        tradeDTO.setCashPayTotal(cashPayTotal.setScale(2, RoundingMode.HALF_UP));
        tradeDTO.setGiftCardDeductItems(new ArrayList<>());
        tradeDTO.getPriceDetailDTO().setGiftCardPrice(BigDecimal.ZERO);
    }

    /**
     * 在CART_PRICE汇总前，按已勾选SKU明细计算当前应付金额。
     *
     * @param tradeDTO 交易上下文
     * @return 当前应付金额，单位元
     */
    private BigDecimal calculateOrderAmountBeforeCartSummary(TradeDTO tradeDTO) {
        BigDecimal orderAmount = BigDecimal.ZERO.setScale(2, RoundingMode.HALF_UP);
        List<CartSkuVO> checkedSkus = tradeDTO.getCheckedSkuList();
        if (CollUtil.isNotEmpty(checkedSkus)) {
            for (CartSkuVO sku : checkedSkus) {
                if (sku.getPriceDetailDTO() == null) {
                    continue;
                }
                orderAmount = orderAmount.add(
                        sku.getPriceDetailDTO().getFlowPrice().setScale(2, RoundingMode.HALF_UP)
                ).setScale(2, RoundingMode.HALF_UP);
            }
            return orderAmount;
        }
        return tradeDTO.getPriceDetailDTO().getFlowPrice().setScale(2, RoundingMode.HALF_UP);
    }

    /**
     * 清理所有已勾选 SKU 上一次渲染残留的礼品卡抵扣金额，确保重复渲染幂等。
     *
     * @param tradeDTO 交易上下文
     */
    private void clearSkuGiftCardPrice(TradeDTO tradeDTO) {
        for (CartSkuVO sku : tradeDTO.getCheckedSkuList()) {
            if (sku.getPriceDetailDTO() != null) {
                sku.getPriceDetailDTO().setGiftCardPrice(BigDecimal.ZERO);
            }
        }
    }

    /**
     * 将礼品卡抵扣总额按SKU金额比例分摊，尾差归最后一个SKU。
     *
     * @param tradeDTO      交易上下文
     * @param totalGiftCard 本次礼品卡总抵扣金额，单位元
     */
    private void allocateGiftCardToSku(TradeDTO tradeDTO, BigDecimal totalGiftCard) {
        if (totalGiftCard == null || totalGiftCard.compareTo(BigDecimal.ZERO) <= 0) {
            return;
        }
        List<CartSkuVO> checkedSkus = tradeDTO.getCheckedSkuList();
        if (CollUtil.isEmpty(checkedSkus)) {
            return;
        }
        BigDecimal goodsTotal = BigDecimal.ZERO;
        for (CartSkuVO sku : checkedSkus) {
            if (sku.getPriceDetailDTO() == null) {
                continue;
            }
            goodsTotal = goodsTotal.add(sku.getPriceDetailDTO().getGoodsPrice().setScale(2, RoundingMode.HALF_UP));
        }
        if (goodsTotal.compareTo(BigDecimal.ZERO) <= 0) {
            return;
        }
        BigDecimal assigned = BigDecimal.ZERO;
        for (int i = 0; i < checkedSkus.size(); i++) {
            CartSkuVO sku = checkedSkus.get(i);
            PriceDetailDTO detailDTO = sku.getPriceDetailDTO();
            if (detailDTO == null) {
                continue;
            }
            BigDecimal skuGoods = detailDTO.getGoodsPrice().setScale(2, RoundingMode.HALF_UP);
            BigDecimal skuGiftCard;
            if (i == checkedSkus.size() - 1) {
                skuGiftCard = totalGiftCard.subtract(assigned).setScale(2, RoundingMode.HALF_UP);
            } else {
                BigDecimal ratio = skuGoods.divide(goodsTotal, 10, RoundingMode.HALF_UP);
                skuGiftCard = totalGiftCard.multiply(ratio).setScale(2, RoundingMode.HALF_UP);
                assigned = assigned.add(skuGiftCard);
            }
            if (skuGiftCard.compareTo(BigDecimal.ZERO) < 0) {
                throw new ServiceException(ResultCode.PARAMS_ERROR, "礼品卡分摊金额异常");
            }
            BigDecimal remainFlow = CurrencyUtil.scaleMoney(detailDTO.getFlowPrice()
                    .subtract(detailDTO.getGiftCardPrice()), RoundingMode.HALF_UP);
            if (skuGiftCard.compareTo(remainFlow) > 0) {
                skuGiftCard = remainFlow;
            }
            detailDTO.setGiftCardPrice(skuGiftCard);
        }
    }
}
