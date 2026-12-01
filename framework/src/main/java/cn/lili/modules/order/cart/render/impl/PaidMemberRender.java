package cn.lili.modules.order.cart.render.impl;

import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.member.entity.dos.PaidMemberOrder;
import cn.lili.modules.member.service.PaidMemberService;
import cn.lili.modules.member.util.PaidMemberRules;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.enums.RenderStepEnums;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.cart.render.CartRenderStep;
import cn.lili.modules.order.order.entity.dto.DiscountPriceItem;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.system.entity.dto.PaidMemberSetting;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;

/**
 * 付费会员价渲染器
 * <p>
 * 关键业务规则：
 * <ul>
 *     <li>仅对普通购物车（{@link CartTypeEnum#CART}）与立即购买（{@link CartTypeEnum#BUY_NOW}）生效；拼团、积分、砍价等专用活动订单不叠加会员折扣。</li>
 *     <li>折扣规则以用户当前有效会员订单的成交快照为准，不受后续后台改配影响。</li>
 *     <li>会员优惠差额由平台全额补贴，记录至 {@link PriceDetailDTO#getPaidMemberSubsidy()}，不影响商家结算基数。</li>
 *     <li>校验阶段已命中单品活动价（{@code purchasePrice != sku.price}）的商品不叠加会员价；后续满减、优惠券在会员价基础上继续计算。</li>
 * </ul>
 *
 * @author Bulbasaur
 * @since 2026-11-04
 */
@Service
@RequiredArgsConstructor
public class PaidMemberRender implements CartRenderStep {

    /** 付费会员服务，提供当前有效会员资格与成交快照折扣规则 */
    private final PaidMemberService service;

    @Override
    public RenderStepEnums step() {
        return RenderStepEnums.PAID_MEMBER;
    }

    @Override
    public void render(TradeDTO trade) {
        // 1. 仅普通购物车与立即购买参与会员价，活动专用订单直接跳过
        if (trade.getCartTypeEnum() != CartTypeEnum.CART && trade.getCartTypeEnum() != CartTypeEnum.BUY_NOW) {
            return;
        }
        // 2. 查询当前买家有效付费会员订单及对应成交规则快照
        PaidMemberOrder membership = service.active(trade.getMemberId());
        if (membership == null) {
            return;
        }
        PaidMemberSetting config = service.snapshot(membership);

        // 3. 逐店逐项计算已勾选 SKU 的会员价与平台补贴
        for (CartVO cart : trade.getCartList()) {
            for (CartSkuVO item : cart.getCheckedSkuList()) {
                GoodsSku sku = item.getGoodsSku();
                // 商品在校验阶段已命中单品活动价时不叠加会员折扣；满减和优惠券由后续渲染步骤继续处理
                if (item.getPurchasePrice() == null || sku.getPrice() == null
                        || item.getPurchasePrice().compareTo(sku.getPrice()) != 0) {
                    continue;
                }
                // 读取快照中该 SKU 对应的折扣（10 折及以上表示无优惠）
                BigDecimal rate = service.discount(config, sku);
                if (rate == null || rate.compareTo(BigDecimal.TEN) >= 0) {
                    continue;
                }
                // 计算折后单价及整行平台补贴金额（原价 - 会员价）* 数量
                BigDecimal unit = PaidMemberRules.price(sku.getPrice(), rate);
                BigDecimal quantity = BigDecimal.valueOf(item.getNum());
                BigDecimal subsidy = sku.getPrice().subtract(unit).multiply(quantity);
                if (subsidy.signum() <= 0) {
                    continue;
                }

                // 4. 初始化原价基数并写入会员补贴、折后单价/小计与优惠明细
                // 本步骤先于商品促销执行，需先初始化 originalPrice 与 goodsPrice，避免首次渲染基数为零
                PriceDetailDTO price = item.getPriceDetailDTO();
                BigDecimal original = sku.getPrice().multiply(quantity);
                price.setOriginalPrice(original);
                price.setGoodsPrice(original);
                price.setPaidMemberSubsidy(subsidy);

                // 更新购物车行成交单价与小计，供后续满减/优惠券门槛计算使用
                item.setPurchasePrice(unit);
                item.setUtilPrice(unit);
                item.setSubTotal(unit.multiply(quantity));

                // 累加优惠总额并追加会员优惠明细快照，供订单落库与退款分摊溯源
                price.setDiscountPrice(CurrencyUtil.addMoney(price.getDiscountPrice(), subsidy));
                price.getDiscountPriceDetail().add(DiscountPriceItem.builder()
                        .discountPrice(subsidy)
                        .promotionId(membership.getId())
                        .promotionTypeEnum(PromotionTypeEnum.PAID_MEMBER)
                        .skuId(sku.getId())
                        .goodsId(sku.getGoodsId())
                        .build());
            }
        }
    }
}
