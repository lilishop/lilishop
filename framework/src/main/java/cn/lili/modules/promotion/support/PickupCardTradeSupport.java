package cn.lili.modules.promotion.support;

import cn.lili.common.enums.ClientTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.context.UserContext;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.member.entity.dos.MemberAddress;
import cn.lili.modules.member.service.MemberAddressService;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.render.impl.CartPriceRender;
import cn.lili.modules.order.cart.render.impl.CartSnRender;
import cn.lili.modules.order.cart.render.impl.CheckDataRender;
import cn.lili.modules.order.cart.render.impl.SkuFreightRender;
import cn.lili.modules.order.order.entity.dto.PriceDetailDTO;
import cn.lili.modules.promotion.entity.dos.GiftCardCashActivity;
import cn.lili.modules.promotion.entity.dos.GiftCardCashCredential;
import cn.lili.modules.promotion.entity.dto.PickupCardRedeemDTO;
import cn.lili.modules.promotion.mapper.GiftCardCashActivityMapper;
import cn.lili.modules.promotion.service.PickupCardRuleService;
import com.alibaba.fastjson2.JSON;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.Date;
import java.util.HashMap;
import java.util.Objects;

/**
 * 提货卡专用交易组装与渲染支撑组件。
 * 只执行商品有效性、收货地址、配送范围和全额免邮结算渲染，跳过所有促销、会员价、积分和分销逻辑。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Component
@RequiredArgsConstructor
public class PickupCardTradeSupport {

    /** 提货卡规则校验服务 */
    private final PickupCardRuleService pickupCardRuleService;

    /** 礼品卡活动持久层 */
    private final GiftCardCashActivityMapper activityMapper;

    /** 商品规格服务 */
    private final GoodsSkuService goodsSkuService;

    /** 会员收货地址服务 */
    private final MemberAddressService memberAddressService;

    /** 购物车商品校验渲染器 */
    private final CheckDataRender checkDataRender;

    /** 商品运费渲染器 */
    private final SkuFreightRender freightRender;

    /** 购物车价格渲染器 */
    private final CartPriceRender priceRender;

    /** 交易单号渲染器 */
    private final CartSnRender snRender;

    /**
     * 校验提货卡状态、所选商品与收货地址，并组装免邮、无促销的提货交易草稿。
     *
     * @param memberId 当前会员 ID
     * @param card     已通过归属校验的提货卡凭证
     * @param dto      提货兑换参数
     * @return 完成商品与价格渲染的交易对象
     */
    public TradeDTO buildTrade(String memberId, GiftCardCashCredential card, PickupCardRedeemDTO dto) {
        if (!"BOUND".equals(card.getStatus()) || !Objects.equals(memberId, card.getActivateMemberId())
                || card.getActivateTime() == null || card.getPickupTradeSn() != null
                || (card.getExpireTime() != null && !card.getExpireTime().after(new Date()))) {
            throw error("提货卡未激活、已使用或已过期");
        }
        GiftCardCashActivity activity = activityMapper.selectById(card.getActivityId());
        if (activity == null || Boolean.TRUE.equals(activity.getDeleteFlag())) {
            throw error("提货卡活动不存在");
        }
        pickupCardRuleService.validateSelection(
                activity.getPickupMode(), activity.getPickupCount(),
                JSON.parseArray(activity.getPickupSkuIds(), String.class), dto.getSkuIds(), true);
        MemberAddress address = memberAddressService.getMemberAddress(dto.getAddressId());
        if (address == null || !Objects.equals(memberId, address.getMemberId()) || Boolean.TRUE.equals(address.getDeleteFlag())) {
            throw error("收货地址不存在或不属于当前会员");
        }
        TradeDTO trade = new TradeDTO(CartTypeEnum.BUY_NOW);
        trade.setClientType(resolveClientType(dto.getClient()));
        trade.setMemberId(memberId);
        trade.setMemberName(UserContext.getCurrentUser().getUsername());
        trade.setMemberAddress(address);
        trade.setPickupCardId(card.getId());
        for (String id : dto.getSkuIds()) {
            GoodsSku sku = goodsSkuService.getById(id);
            if (!pickupCardRuleService.isValidSku(sku) || goodsSkuService.getStock(id) < 1) {
                throw error("所选商品已下架或库存不足，请重新选择");
            }
            CartSkuVO item = new CartSkuVO(sku, new HashMap<>());
            item.setCartType(CartTypeEnum.BUY_NOW);
            item.setNum(1);
            trade.getSkuList().add(item);
        }
        checkDataRender.render(trade);
        if (trade.getCheckedSkuList().size() != dto.getSkuIds().size()) {
            throw error("部分商品已失效，请刷新后重试");
        }
        for (CartSkuVO item : trade.getSkuList()) {
            item.setPromotionMap(new HashMap<>());
            BigDecimal price = item.getGoodsSku().getPrice() == null
                    ? BigDecimal.ZERO : item.getGoodsSku().getPrice().setScale(2, RoundingMode.HALF_UP);
            item.setPurchasePrice(price);
            item.setUtilPrice(price);
            item.setSubTotal(price);
            PriceDetailDTO prices = new PriceDetailDTO();
            prices.setGoodsPrice(price);
            prices.setOriginalPrice(price);
            prices.setGiftCardPrice(price);
            // 佣金与分销均为零，商家结算基数完整保留商品销售价。
            item.setPriceDetailDTO(prices);
        }
        freightRender.render(trade);
        if (trade.getNotSupportFreight() != null && !trade.getNotSupportFreight().isEmpty()) {
            throw error("收货地址不在所选商品配送范围内");
        }
        trade.getSkuList().forEach(item -> item.getPriceDetailDTO().setFreightPrice(BigDecimal.ZERO));
        priceRender.render(trade);
        return trade;
    }

    /**
     * 为提货交易生成交易号与订单号。
     *
     * @param tradeDTO 待渲染单号的交易对象
     */
    public void renderSn(TradeDTO tradeDTO) {
        snRender.render(tradeDTO);
    }

    /**
     * 沿用普通订单客户端枚举，兼容旧请求缺省来源，拒绝非法来源值。
     *
     * @param client 客户端上报来源，仅作订单来源记录，不参与价格及权益判断
     * @return 订单持久化使用的客户端枚举名称
     */
    private String resolveClientType(String client) {
        if (client == null || client.isBlank()) {
            return ClientTypeEnum.UNKNOWN.name();
        }
        try {
            return ClientTypeEnum.valueOf(client.trim()).name();
        } catch (IllegalArgumentException e) {
            throw error("客户端来源不正确");
        }
    }

    /**
     * 将规则错误转换为业务异常，保持现有 API 错误响应格式。
     *
     * @param message 错误提示
     * @return 业务异常
     */
    private static ServiceException error(String message) {
        return new ServiceException(ResultCode.PARAMS_ERROR, message);
    }
}
