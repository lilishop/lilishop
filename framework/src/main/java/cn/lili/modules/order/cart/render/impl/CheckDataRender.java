package cn.lili.modules.order.cart.render.impl;

import cn.hutool.core.collection.CollUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.enums.GoodsAuthEnum;
import cn.lili.modules.goods.entity.enums.GoodsStatusEnum;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.enums.DeliveryMethodEnum;
import cn.lili.modules.order.cart.entity.enums.RenderStepEnums;
import cn.lili.modules.order.cart.entity.vo.CartSkuVO;
import cn.lili.modules.order.cart.entity.vo.CartVO;
import cn.lili.modules.order.cart.render.CartRenderStep;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.Pintuan;
import cn.lili.modules.promotion.entity.dos.PointsGoods;
import cn.lili.modules.promotion.entity.vos.CouponVO;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import com.alibaba.fastjson2.JSON;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Collectors;

/**
 * 商品有效性校验
 *
 * @author Chopper
 * @since 2020-07-02 14:47
 */
@Service
@Slf4j
@RequiredArgsConstructor
public class CheckDataRender implements CartRenderStep {

    /** 商品 SKU 服务 */
    private final GoodsSkuService goodsSkuService;
    /** 订单服务 */
    private final OrderService orderService;
    /** 会员服务 */
    private final MemberService memberService;
    /** 促销商品服务 */
    private final PromotionGoodsService promotionGoodsService;

    @Override
    public RenderStepEnums step() {
        return RenderStepEnums.CHECK_DATA;
    }

    @Override
    public void render(TradeDTO tradeDTO) {
        // 校验商品有效性
        checkData(tradeDTO);
        // 预校验
        preCalibration(tradeDTO);
        // 店铺分组数据初始化
        groupStore(tradeDTO);
    }

    /**
     * 校验商品属性
     *
     * @param tradeDTO 购物车视图
     */
    private void checkData(TradeDTO tradeDTO) {
        List<CartSkuVO> cartSkuVOS = tradeDTO.getSkuList();
        if (CollUtil.isEmpty(cartSkuVOS)) {
            return;
        }

        // 循环购物车中的商品
        for (CartSkuVO cartSkuVO : cartSkuVOS) {
            // 如果失效，确认sku为未选中状态
            if (Boolean.TRUE.equals(cartSkuVO.getInvalid())) {
                cartSkuVO.setChecked(false);
            }

            // 缓存中的商品信息
            GoodsSku dataSku = goodsSkuService.getGoodsSkuByIdFromCache(cartSkuVO.getGoodsSku().getId());

            // 商品上架状态判定：sku为空、sku非上架状态、sku审核不通过
            boolean checkGoodsStatus = dataSku == null
                    || !GoodsAuthEnum.PASS.name().equals(dataSku.getAuthFlag())
                    || !GoodsStatusEnum.UPPER.name().equals(dataSku.getMarketEnable());
            // 商品有效性判定：sku不为空且sku的更新时间在购物车sku的更新时间之后
            boolean checkGoodsValid = dataSku != null
                    && dataSku.getUpdateTime() != null
                    && cartSkuVO.getGoodsSku() != null
                    && cartSkuVO.getGoodsSku().getUpdateTime() != null
                    && dataSku.getUpdateTime().after(cartSkuVO.getGoodsSku().getUpdateTime());

            if (checkGoodsValid) {
                cartSkuVO.rebuildBySku(dataSku);
            }
            if (checkGoodsStatus) {
                cartSkuVO.setChecked(false);
                cartSkuVO.setInvalid(true);
                cartSkuVO.setErrorMessage("商品已下架");
                continue;
            }
            // 商品恢复上架后重置失效标记
            cartSkuVO.setInvalid(false);

            // 商品库存判定。预约商品 SKU quantity 固定为 0，可售性在结算页按时段校验
            boolean appointmentGoods = GoodsTypeEnum.APPOINTMENT_GOODS.name().equals(dataSku.getGoodsType());
            int stock = dataSku.getQuantity() == null ? 0 : dataSku.getQuantity();
            if (!appointmentGoods && stock < cartSkuVO.getNum()) {
                cartSkuVO.setChecked(false);
                cartSkuVO.setErrorMessage("商品库存不足,现有库存数量[" + stock + "]");
                continue;
            }
            // 库存充足时清理历史缺货/下架提示
            cartSkuVO.setErrorMessage(null);

            // 普通购买每次刷新活动，覆盖加购后才开始/创建的单品立减，不能只检查旧购物车已有的活动。
            if (!CartTypeEnum.POINTS.equals(cartSkuVO.getCartType()) &&
                    (tradeDTO.getCartTypeEnum() == CartTypeEnum.CART || tradeDTO.getCartTypeEnum() == CartTypeEnum.BUY_NOW
                            || tradeDTO.getCartTypeEnum() == CartTypeEnum.VIRTUAL
                            || CollUtil.isNotEmpty(cartSkuVO.getNotFilterPromotionMap())
                            || Boolean.TRUE.equals(cartSkuVO.getGoodsSku().getPromotionFlag()))) {
                // 获取当前最新的促销信息
                cartSkuVO.setPromotionMap(this.promotionGoodsService.getCurrentGoodsPromotion(cartSkuVO.getGoodsSku(), tradeDTO.getCartTypeEnum().name()));
                // 设定商品价格
                BigDecimal goodsPrice = Boolean.TRUE.equals(cartSkuVO.getGoodsSku().getPromotionFlag()) && cartSkuVO.getGoodsSku().getPromotionPrice() != null
                        ? cartSkuVO.getGoodsSku().getPromotionPrice() : cartSkuVO.getGoodsSku().getPrice();
                cartSkuVO.setPurchasePrice(goodsPrice);
                cartSkuVO.setUtilPrice(goodsPrice);
                cartSkuVO.setSubTotal(goodsPrice == null ? BigDecimal.ZERO
                        : CurrencyUtil.scaleMoney(CurrencyUtil.mulDecimal(goodsPrice, BigDecimal.valueOf(cartSkuVO.getNum())), RoundingMode.HALF_UP));
            }
        }
    }

    /**
     * 店铺分组
     *
     * @param tradeDTO 交易上下文
     */
    private void groupStore(TradeDTO tradeDTO) {
        List<CartVO> cartList = new ArrayList<>();
        if (CollUtil.isEmpty(tradeDTO.getCartList())) {
            // 根据店铺分组
            Map<String, List<CartSkuVO>> storeCollect = tradeDTO.getSkuList().stream().collect(Collectors.groupingBy(CartSkuVO::getStoreId));
            for (Map.Entry<String, List<CartSkuVO>> storeCart : storeCollect.entrySet()) {
                if (!storeCart.getValue().isEmpty()) {
                    CartVO cartVO = new CartVO(storeCart.getValue().get(0));
                    if (CharSequenceUtil.isEmpty(cartVO.getDeliveryMethod())) {
                        // 店铺购物车含 E_COUPON 时默认虚拟发货，无需物流地址
                        boolean eCouponStore = storeCart.getValue().stream()
                                .anyMatch(s -> s.getGoodsSku() != null
                                        && GoodsTypeEnum.E_COUPON.name().equals(s.getGoodsSku().getGoodsType()));
                        cartVO.setDeliveryMethod(eCouponStore
                                ? DeliveryMethodEnum.VIRTUAL.name()
                                : DeliveryMethodEnum.LOGISTICS.name());
                    }
                    cartVO.setSkuList(storeCart.getValue());
                    try {
                        // 筛选属于当前店铺的优惠券
                        storeCart.getValue().forEach(i -> i.getPromotionMap().forEach((key, value) -> {
                            if (key.contains(PromotionTypeEnum.COUPON.name())) {
                                Coupon coupon = convertPromotion(value, Coupon.class);
                                if (coupon != null && storeCart.getKey().equals(coupon.getStoreId())) {
                                    cartVO.getCanReceiveCoupon().add(new CouponVO(coupon));
                                }
                            }
                        }));
                    } catch (Exception e) {
                        log.error("筛选属于当前店铺的优惠券发生异常！", e);
                    }
                    storeCart.getValue().stream().filter(i -> Boolean.TRUE.equals(i.getChecked())).findFirst().ifPresent(cartSkuVO -> cartVO.setChecked(true));
                    cartList.add(cartVO);
                }
            }
            tradeDTO.setCartList(cartList);
        }
    }

    /**
     * 订单预校验
     * 1、自己拼团自己创建的拼团判定、拼团限购
     * 2、积分购买，积分足够与否
     *
     * @param tradeDTO 交易上下文
     */
    private void preCalibration(TradeDTO tradeDTO) {
        if (CollUtil.isEmpty(tradeDTO.getSkuList())) {
            return;
        }
        Map<String, Object> firstPromotionMap = tradeDTO.getSkuList().get(0).getPromotionMap();
        // 拼团订单预校验
        if (CartTypeEnum.PINTUAN.equals(tradeDTO.getCartTypeEnum())) {
            // 拼团判定，不能参与自己创建的拼团
            if (tradeDTO.getParentOrderSn() != null) {
                Order parentOrder = orderService.getBySn(tradeDTO.getParentOrderSn());
                if (parentOrder != null && UserContext.requireCurrentUserId().equals(parentOrder.getMemberId())) {
                    throw new ServiceException(ResultCode.PINTUAN_JOIN_ERROR);
                }
            }
            // 判断拼团商品的限购数量
            if (CollUtil.isNotEmpty(firstPromotionMap)) {
                Optional<Map.Entry<String, Object>> pintuanPromotions = firstPromotionMap.entrySet().stream()
                        .filter(i -> i.getKey().contains(PromotionTypeEnum.PINTUAN.name()))
                        .findFirst();
                if (pintuanPromotions.isPresent()) {
                    Pintuan pintuan = convertPromotion(pintuanPromotions.get().getValue(), Pintuan.class);
                    Integer limitNum = pintuan == null ? null : pintuan.getLimitNum();
                    if (limitNum != null && limitNum != 0) {
                        for (CartSkuVO cartSkuVO : tradeDTO.getSkuList()) {
                            if (cartSkuVO.getNum() > limitNum) {
                                throw new ServiceException(ResultCode.PINTUAN_LIMIT_NUM_ERROR);
                            }
                        }
                    }
                }
            }
        } else if (CartTypeEnum.POINTS.equals(tradeDTO.getCartTypeEnum()) && CollUtil.isNotEmpty(firstPromotionMap)) {
            // 积分商品，判断用户积分是否满足
            Optional<Map.Entry<String, Object>> pointsPromotions = firstPromotionMap.entrySet().stream()
                    .filter(i -> i.getKey().contains(PromotionTypeEnum.POINTS_GOODS.name()))
                    .findFirst();
            if (pointsPromotions.isPresent()) {
                PointsGoods pointsGoods = convertPromotion(pointsPromotions.get().getValue(), PointsGoods.class);
                if (pointsGoods == null) {
                    throw new ServiceException(ResultCode.POINT_GOODS_ERROR);
                }
                Member member = memberService.getUserInfo();
                if (member == null || member.getPoint() == null || member.getPoint() < pointsGoods.getPoints()) {
                    throw new ServiceException(ResultCode.USER_POINTS_ERROR);
                }
            }
        }
    }

    /**
     * 将促销映射中的值安全转换为目标类型，兼容实体实例、JSON 字符串与通用 Map/JSONObject。
     *
     * @param value       促销映射值
     * @param targetClass 目标类型
     * @param <T>         目标泛型
     * @return 转换后的目标对象，输入为空时返回 null
     */
    private <T> T convertPromotion(Object value, Class<T> targetClass) {
        if (value == null) {
            return null;
        }
        if (targetClass.isInstance(value)) {
            return targetClass.cast(value);
        }
        if (value instanceof String json) {
            return JSON.parseObject(json, targetClass);
        }
        return JSON.parseObject(JSON.toJSONString(value), targetClass);
    }
}
