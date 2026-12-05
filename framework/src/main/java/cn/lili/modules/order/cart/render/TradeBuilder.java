package cn.lili.modules.order.cart.render;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.service.CardKeyService;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.enums.RenderStepEnums;
import cn.lili.modules.order.cart.support.CartTradeCacheSupport;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.service.TradeService;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 交易构造&&创建
 * 交易上下文从公共缓存组件读取，不回调购物车业务服务。
 *
 * @author Chopper
 * @since2020-04-01 9:47 下午
 */
@Service
@Slf4j
@RequiredArgsConstructor
public class TradeBuilder {

    /** 购物车渲染步骤集合 */
    private final List<CartRenderStep> cartRenderSteps;
    /** 交易服务 */
    private final TradeService tradeService;
    /** 购物车交易上下文缓存支撑 */
    private final CartTradeCacheSupport tradeCache;
    /** 电子卡密服务 */
    private final CardKeyService cardKeyService;


    /**
     * 构造购物车
     * 购物车与结算信息不一致的地方主要是优惠券计算和运费计算，其他规则都是一致都
     *
     * @param checkedWay 购物车类型
     * @return 购物车展示信息
     */
    public TradeDTO buildCart(CartTypeEnum checkedWay) {
        //读取对应购物车的商品信息
        TradeDTO tradeDTO = tradeCache.readDTO(checkedWay);

        //购物车需要将交易中的优惠券取消掉
        if (checkedWay.equals(CartTypeEnum.CART)) {
            tradeDTO.setStoreCoupons(null);
            tradeDTO.setPlatformCoupon(null);
        }

        //按照计划进行渲染
        renderCartBySteps(tradeDTO, RenderStepStatement.cartRender);
        return tradeDTO;
    }

    /**
     * 构造结算页面；纯 E_COUPON 仍归一化免地址/虚拟发货，渲染链按 cartType 复用标准步骤。
     */
    public TradeDTO buildChecked(CartTypeEnum checkedWay) {
        //读取对应购物车的商品信息
        TradeDTO tradeDTO = tradeCache.readDTO(checkedWay);
        if (cardKeyService.isECouponOnlyTrade(tradeDTO)) {
            cardKeyService.normalizeECouponTrade(tradeDTO);
        }
        if (isSingle(checkedWay)) {
            renderCartBySteps(tradeDTO, RenderStepStatement.checkedSingleRender);
        } else if (checkedWay.equals(CartTypeEnum.PINTUAN)) {
            renderCartBySteps(tradeDTO, RenderStepStatement.pintuanTradeRender);
        } else {
            renderCartBySteps(tradeDTO, RenderStepStatement.checkedRender);
        }

        return tradeDTO;
    }

    /**
     * 创建一笔交易
     * 1.构造交易
     * 2.创建交易
     * <p>E_COUPON 按 cartType 复用标准 tradeRender / pintuanTradeRender / singleTradeRender。
     *
     * @param tradeDTO 交易模型
     * @return 交易信息
     */
    public Trade createTrade(TradeDTO tradeDTO) {

        if (cardKeyService.isECouponOnlyTrade(tradeDTO)) {
            cardKeyService.normalizeECouponTrade(tradeDTO);
        }
        if (isSingle(tradeDTO.getCartTypeEnum())) {
            renderCartBySteps(tradeDTO, RenderStepStatement.singleTradeRender);
        } else if (tradeDTO.getCartTypeEnum().equals(CartTypeEnum.PINTUAN)) {
            renderCartBySteps(tradeDTO, RenderStepStatement.pintuanTradeRender);
        } else {
            renderCartBySteps(tradeDTO, RenderStepStatement.tradeRender);
        }

        //添加order订单及order_item子订单并返回
        return tradeService.createTrade(tradeDTO);
    }

    /**
     * 是否为单品渲染
     *
     * @param checkedWay 购物车类型
     * @return 返回是否单品
     */
    private boolean isSingle(CartTypeEnum checkedWay) {
        //拼团   积分   砍价商品

        return (checkedWay.equals(CartTypeEnum.POINTS) || checkedWay.equals(CartTypeEnum.KANJIA));
    }

    /**
     * 根据渲染步骤顺序执行购物车算价与校验。
     * <p>
     * 任意渲染步骤发生非预期异常时必须 Fail-Fast 中止，禁止静默跳过导致运费缺失、优惠未核验或错误金额生单。
     *
     * @param tradeDTO      交易 DTO
     * @param defaultRender 渲染步骤序列
     */
    private void renderCartBySteps(TradeDTO tradeDTO, RenderStepEnums[] defaultRender) {
        for (RenderStepEnums step : defaultRender) {
            for (CartRenderStep render : cartRenderSteps) {
                if (!render.step().equals(step)) {
                    continue;
                }
                try {
                    render.render(tradeDTO);
                } catch (ServiceException e) {
                    throw e;
                } catch (Exception e) {
                    log.error("购物车渲染步骤 [{} - {}] 执行异常，中止算价以防止错误金额生单",
                            step, render.getClass().getSimpleName(), e);
                    throw new ServiceException(ResultCode.ORDER_ERROR, "购物车结算渲染异常，请稍后重试");
                }
            }
        }
    }
}
