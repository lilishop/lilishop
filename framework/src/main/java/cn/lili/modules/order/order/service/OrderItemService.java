package cn.lili.modules.order.order.service;

import cn.hutool.core.date.DateTime;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dto.OrderItemOperationDTO;
import cn.lili.modules.order.order.entity.enums.CommentStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderComplaintStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderItemAfterSaleStatusEnum;
import com.baomidou.mybatisplus.core.conditions.Wrapper;

import java.util.Collection;
import java.util.List;

/**
 * 子订单业务层
 *
 * @author Chopper
 * @since 2020/11/17 7:36 下午
 */
public interface OrderItemService {

    /**
     * 按条件查询单条子订单
     *
     * @param queryWrapper 查询条件
     * @return 子订单
     */
    OrderItem getOne(Wrapper<OrderItem> queryWrapper);

    /**
     * 按条件查询子订单列表
     *
     * @param queryWrapper 查询条件
     * @return 子订单列表
     */
    List<OrderItem> list(Wrapper<OrderItem> queryWrapper);

    /**
     * 批量保存子订单
     *
     * @param entities 子订单集合
     * @return 是否保存成功
     */
    boolean saveBatch(Collection<OrderItem> entities);

    /**
     * 按主键更新子订单
     *
     * @param entity 子订单实体
     * @return 是否更新成功
     */
    boolean updateById(OrderItem entity);

    /**
     * 按主键批量更新子订单
     *
     * @param entities 子订单集合
     * @return 是否更新成功
     */
    boolean updateBatchById(Collection<OrderItem> entities);

    /**
     * 按条件更新子订单
     *
     * @param updateWrapper 更新条件
     * @return 是否更新成功
     */
    boolean update(Wrapper<OrderItem> updateWrapper);

    /**
     * 更新评论状态
     *
     * @param orderItemSn       子订单编号
     * @param commentStatusEnum 评论状态枚举
     */
    void updateCommentStatus(String orderItemSn, CommentStatusEnum commentStatusEnum);

    /**
     * 更新可申请售后状态
     *
     * @param orderItemSn                  子订单编号
     * @param orderItemAfterSaleStatusEnum 售后状态枚举
     */
    void updateAfterSaleStatus(String orderItemSn, OrderItemAfterSaleStatusEnum orderItemAfterSaleStatusEnum);

    /**
     * 更新售后状态
     *
     * @param orderItem 子订单
     */
    void updateByAfterSale(OrderItem orderItem);

    /**
     * 更新订单可投诉状态
     *
     * @param orderSn            订单sn
     * @param skuId              商品skuId
     * @param complainId         订单交易投诉ID
     * @param complainStatusEnum 修改状态
     */
    void updateOrderItemsComplainStatus(String orderSn, String skuId, String complainId, OrderComplaintStatusEnum complainStatusEnum);

    /**
     * 根据子订单编号获取子订单信息
     *
     * @param sn 子订单编号
     * @return 子订单
     */
    OrderItem getBySn(String sn);

    /**
     * 根据订单编号获取子订单列表
     *
     * @param orderSn 订单编号
     * @return 子订单列表
     */
    List<OrderItem> getByOrderSn(String orderSn);

    /**
     * 子订单查询
     *
     * @param orderSn 订单编号
     * @param skuId   skuid
     * @return 子订单
     */
    OrderItem getByOrderSnAndSkuId(String orderSn, String skuId);

    /**
     * 查询待操作的子订单
     *
     * @param orderItemOperationDTO 订单查询参数
     * @return 待操作的子订单列表
     */
    List<OrderItem> waitOperationOrderItem(OrderItemOperationDTO orderItemOperationDTO);

    /**
     * 更新子订单售后状态为过期
     *
     * @param expiredTime 过期时间
     */
    void expiredAfterSaleStatus(DateTime expiredTime);
}
