package cn.lili.modules.order.cart.render.impl;

import cn.hutool.core.text.CharSequenceUtil;
import com.alibaba.fastjson2.JSON;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.goods.entity.dos.Category;
import cn.lili.modules.goods.service.CategoryService;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.enums.RenderStepEnums;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.cart.render.CartRenderStep;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.promotion.entity.dos.KanjiaActivityGoods;
import cn.lili.modules.promotion.entity.dos.PointsGoods;
import cn.lili.modules.store.entity.enums.StoreCommissionModeEnum;
import cn.lili.modules.store.entity.vos.StoreDetailVO;
import cn.lili.modules.store.service.StoreDetailService;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * 平台交易佣金计算渲染器。
 * 兼容按商品分类与按店铺统一比例两种抽佣方式：
 * 店铺配置为 STORE 时按店铺统一比例（支持 0% 免佣）覆盖所有商品；
 * 否则沿用商品末级分类的佣金比例，并在 PriceDetailDTO 上记录来源与比例快照。
 *
 * @author Chopper
 * @see CartVO
 */
@Service
@RequiredArgsConstructor
public class CommissionRender implements CartRenderStep {

    /** 商品分类服务 */
    private final CategoryService categoryService;
    /** 店铺详情服务 */
    private final StoreDetailService storeDetailService;

    @Override
    public RenderStepEnums step() {
        return RenderStepEnums.PLATFORM_COMMISSION;
    }

    @Override
    public void render(TradeDTO tradeDTO) {
        buildCartPrice(tradeDTO);
    }

    /**
     * 购物车佣金计算
     *
     * @param tradeDTO 购物车展示信息
     */
    void buildCartPrice(TradeDTO tradeDTO) {
        //购物车列表
        List<CartVO> cartVOS = tradeDTO.getCartList();

        //计算购物车价格
        for (CartVO cart : cartVOS) {
            // 按店铺维度读取一次佣金配置，避免同店铺多商品重复查询
            StoreDetailVO storeDetail = CharSequenceUtil.isNotBlank(cart.getStoreId())
                    ? storeDetailService.getStoreDetailVO(cart.getStoreId())
                    : null;
            boolean useStoreCommission = storeDetail != null
                    && StoreCommissionModeEnum.STORE.name().equals(storeDetail.getCommissionMode());
            double storeCommissionRate = useStoreCommission && storeDetail.getCommissionRate() != null
                    ? storeDetail.getCommissionRate().doubleValue()
                    : 0D;

            //累加价格
            for (CartSkuVO cartSkuVO : cart.getCheckedSkuList()) {

                PriceDetailDTO priceDetailDTO = cartSkuVO.getPriceDetailDTO();
                applyPlatformCommission(cartSkuVO, priceDetailDTO, useStoreCommission, storeCommissionRate);

                //如果积分订单 积分订单，单独操作订单结算金额和商家结算字段
                if (tradeDTO.getCartTypeEnum().equals(CartTypeEnum.POINTS) && tradeDTO.getSkuList().get(0).getPromotionMap() != null && !tradeDTO.getSkuList().get(0).getPromotionMap().isEmpty()) {
                    Optional<Map.Entry<String, Object>> pointsPromotions = tradeDTO.getSkuList().get(0).getPromotionMap().entrySet().stream().filter(i -> i.getKey().contains(PromotionTypeEnum.POINTS_GOODS.name())).findFirst();
                    if (pointsPromotions.isPresent()) {
                        PointsGoods pointsGoods = JSON.parseObject(JSON.toJSONString(pointsPromotions.get().getValue()), PointsGoods.class);
                        priceDetailDTO.setSettlementPrice(pointsGoods.getSettlementPrice());
                    }
                }
                //如果砍价订单 计算金额，单独操作订单结算金额和商家结算字段
                else if (tradeDTO.getCartTypeEnum().equals(CartTypeEnum.KANJIA) && tradeDTO.getSkuList().get(0).getPromotionMap() != null && !tradeDTO.getSkuList().get(0).getPromotionMap().isEmpty()) {
                    Optional<Map.Entry<String, Object>> kanjiaPromotions = tradeDTO.getSkuList().get(0).getPromotionMap().entrySet().stream().filter(i -> i.getKey().contains(PromotionTypeEnum.KANJIA.name())).findFirst();
                    if (kanjiaPromotions.isPresent()) {
                        KanjiaActivityGoods kanjiaActivityGoods = JSON.parseObject(JSON.toJSONString(kanjiaPromotions.get().getValue()) , KanjiaActivityGoods.class);

                        priceDetailDTO.setSettlementPrice(CurrencyUtil.addMoney(
                                kanjiaActivityGoods.getSettlementPrice(), priceDetailDTO.getBillPrice()));
                    }
                }
            }
        }
    }

    /**
     * 按店铺规则或商品末级分类写入单品平台佣金来源与比例，并触发金额重算。
     *
     * @param cartSkuVO           购物车商品项
     * @param priceDetailDTO      商品项价格明细
     * @param useStoreCommission  当前店铺是否启用按店铺统一比例抽佣
     * @param storeCommissionRate 店铺统一佣金比例（百分数，0-100）
     */
    private void applyPlatformCommission(CartSkuVO cartSkuVO, PriceDetailDTO priceDetailDTO,
                                         boolean useStoreCommission, double storeCommissionRate) {
        if (useStoreCommission) {
            priceDetailDTO.setPlatFormCommissionMode(StoreCommissionModeEnum.STORE.name());
            applyCommissionRate(priceDetailDTO, storeCommissionRate);
            return;
        }
        priceDetailDTO.setPlatFormCommissionMode(StoreCommissionModeEnum.CATEGORY.name());
        String categoryPath = cartSkuVO.getGoodsSku() != null ? cartSkuVO.getGoodsSku().getCategoryPath() : null;
        if (CharSequenceUtil.isBlank(categoryPath)) {
            applyCommissionRate(priceDetailDTO, 0D);
            return;
        }
        String categoryId = categoryPath.substring(categoryPath.lastIndexOf(",") + 1);
        if (CharSequenceUtil.isNotBlank(categoryId)) {
            Category category = categoryService.getCategoryById(categoryId);
            Double commissionRate = category != null && category.getCommissionRate() != null
                    ? category.getCommissionRate()
                    : 0D;
            applyCommissionRate(priceDetailDTO, commissionRate);
        } else {
            applyCommissionRate(priceDetailDTO, 0D);
        }
    }

    /**
     * 写入生效的平台佣金比例；当比例小于等于 0 时先显式归零已计算的佣金，避免店铺免佣或重复渲染残留旧佣金。
     *
     * @param priceDetailDTO 商品项价格明细
     * @param commissionRate 佣金比例，单位百分数
     */
    private void applyCommissionRate(PriceDetailDTO priceDetailDTO, double commissionRate) {
        if (commissionRate <= 0D) {
            priceDetailDTO.setPlatFormCommissionPoint(0D);
            priceDetailDTO.setPlatFormCommission(BigDecimal.ZERO);
            return;
        }
        priceDetailDTO.setPlatFormCommissionPoint(commissionRate);
    }


}
