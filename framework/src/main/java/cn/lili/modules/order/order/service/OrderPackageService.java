package cn.lili.modules.order.order.service;

import cn.lili.modules.order.order.entity.dos.OrderPackage;
import cn.lili.modules.order.order.entity.vo.OrderPackageVO;

import java.util.List;

/**
 * 子订单业务层
 *
 * @author Chopper
 * @since 2020/11/17 7:36 下午
 */
public interface OrderPackageService {

    /**
     * 保存订单包裹
     *
     * @param entity 订单包裹
     * @return 是否保存成功
     */
    boolean save(OrderPackage entity);

    /**
     * 根据订单编号获取订单包裹列表
     *
     * @param orderSn 订单编号
     * @return 订单包裹列表
     */
    List<OrderPackage> orderPackageList(String orderSn);

    /**
     * 获取指定订单编号的所有包裹
     *
     * @param orderSn 订单编号
     * @return 订单包裹视图列表
     */
    List<OrderPackageVO> getOrderPackageVOList(String orderSn);
}
