package cn.lili.modules.promotion.support;

import cn.hutool.core.collection.CollUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.support.GoodsSkuReadSupport;
import cn.lili.modules.order.cart.entity.vo.FullDiscountVO;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.FullDiscountGiftItem;
import cn.lili.modules.promotion.entity.dto.FullDiscountRuleDTO;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

import java.util.ArrayList;
import java.util.List;

/**
 * 满优惠活动详情视图补齐支撑组件，负责补齐参与商品 SKU 元数据与阶梯赠品最新商品信息。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Component
@RequiredArgsConstructor
public class FullDiscountViewSupport {

    /** 商品规格只读支撑组件 */
    private final GoodsSkuReadSupport skuReads;

    /**
     * 为详情 VO 补齐参与商品的 SKU 编码与规格信息；若活动已关闭导致绑定记录被清理，则按 scopeId 兜底重建展示列表。
     *
     * @param fullDiscountVO 满优惠活动详情 VO
     */
    public void enrichPromotionGoodsMetadata(FullDiscountVO fullDiscountVO) {
        if (fullDiscountVO == null || skuReads == null) {
            return;
        }
        List<PromotionGoods> list = fullDiscountVO.getPromotionGoodsList();
        if (CollUtil.isEmpty(list)
                && PromotionsScopeTypeEnum.PORTION_GOODS.name().equals(fullDiscountVO.getScopeType())
                && CharSequenceUtil.isNotBlank(fullDiscountVO.getScopeId())) {
            list = new ArrayList<>();
            for (String rawSkuId : fullDiscountVO.getScopeId().split(",")) {
                String skuId = rawSkuId.trim();
                if (CharSequenceUtil.isBlank(skuId)) {
                    continue;
                }
                GoodsSku sku = skuReads.getGoodsSkuByIdFromCache(skuId);
                if (sku != null) {
                    list.add(new PromotionGoods(sku));
                }
            }
            fullDiscountVO.setPromotionGoodsList(list);
            return;
        }
        if (CollUtil.isEmpty(list)) {
            return;
        }
        for (PromotionGoods item : list) {
            if (item == null || CharSequenceUtil.isBlank(item.getSkuId())) {
                continue;
            }
            GoodsSku sku = skuReads.getGoodsSkuByIdFromCache(item.getSkuId());
            if (sku != null) {
                if (CharSequenceUtil.isBlank(item.getSn())) {
                    item.setSn(sku.getSn());
                }
                if (CharSequenceUtil.isBlank(item.getSimpleSpecs())) {
                    item.setSimpleSpecs(sku.getSimpleSpecs());
                }
            }
        }
    }

    /**
     * 为详情 VO 补齐阶梯赠品及旧版首赠品的最新商品名称与缩略图。
     *
     * @param fullDiscountVO 满优惠活动详情 VO
     */
    public void enrichGiftItemMetadata(FullDiscountVO fullDiscountVO) {
        if (fullDiscountVO == null || CollUtil.isEmpty(fullDiscountVO.getRuleList())) {
            return;
        }
        for (FullDiscountRuleDTO rule : fullDiscountVO.getRuleList()) {
            if (rule == null || CollUtil.isEmpty(rule.getGiftItems())) {
                continue;
            }
            for (FullDiscountGiftItem item : rule.getGiftItems()) {
                if (item != null && CharSequenceUtil.isNotBlank(item.getSkuId())
                        && CharSequenceUtil.isBlank(item.getGoodsName()) && skuReads != null) {
                    GoodsSku sku = skuReads.getGoodsSkuByIdFromCache(item.getSkuId());
                    if (sku != null) {
                        item.setGoodsId(sku.getGoodsId());
                        item.setGoodsName(sku.getGoodsName());
                        item.setThumbnail(sku.getThumbnail());
                        item.setSimpleSpecs(sku.getSimpleSpecs());
                        item.setGoodsType(sku.getGoodsType());
                        item.setPrice(sku.getPrice());
                    }
                }
            }
        }
        if (Boolean.TRUE.equals(fullDiscountVO.getGiftFlag()) && CharSequenceUtil.isNotBlank(fullDiscountVO.getGiftId())
                && CharSequenceUtil.isBlank(fullDiscountVO.getGiftSkuName()) && skuReads != null) {
            String firstSkuId = fullDiscountVO.getGiftId().split(",")[0].trim();
            GoodsSku sku = skuReads.getGoodsSkuByIdFromCache(firstSkuId);
            if (sku != null) {
                fullDiscountVO.setGiftSkuId(firstSkuId);
                fullDiscountVO.setGiftSkuName(sku.getGoodsName());
                fullDiscountVO.setGiftSkuThumbnail(sku.getThumbnail());
            }
        }
    }
}
