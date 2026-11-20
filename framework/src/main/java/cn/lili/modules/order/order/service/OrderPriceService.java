package cn.lili.modules.order.order.service;

/**
 * 订单线下收款服务
 *
 * @author Chopper
 * @since 2020/11/17 7:36 下午
 */
public interface OrderPriceService {

    /**
     * 管理员订单付款
     *
     * @param orderSn 订单编号
     */
    void adminPayOrder(String orderSn);
}
