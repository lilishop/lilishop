package cn.lili.modules.order.order.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.order.entity.dos.OrderComplaint;
import cn.lili.modules.order.order.entity.dto.OrderComplaintDTO;
import cn.lili.modules.order.order.entity.vo.OrderComplaintOperationParams;
import cn.lili.modules.order.order.entity.vo.OrderComplaintSearchParams;
import cn.lili.modules.order.order.entity.vo.OrderComplaintVO;
import cn.lili.modules.order.order.entity.vo.StoreAppealVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * 交易投诉业务层
 *
 * @author paulG
 * @since 2020/12/4
 **/
public interface OrderComplaintService {

    /**
     * 按条件更新交易投诉记录
     *
     * @param updateWrapper 更新条件
     * @return 是否更新成功
     */
    boolean update(Wrapper<OrderComplaint> updateWrapper);

    /**
     * 分页获取交易投诉信息
     *
     * @param searchParams 查询参数
     * @param pageVO       分页参数
     * @return 交易投诉信息
     */
    IPage<OrderComplaint> getOrderComplainByPage(OrderComplaintSearchParams searchParams, PageVO pageVO);

    /**
     * 获取交易投诉详情
     *
     * @param id 交易投诉ID
     * @return 交易投诉详情
     */
    OrderComplaintVO getOrderComplainById(String id);

    /**
     * 获取交易投诉详情
     *
     * @param storeId 店铺id
     * @return 交易投诉详情
     */
    OrderComplaint getOrderComplainByStoreId(String storeId);

    /**
     * 为当前买家被商家拒绝或终止的售后添加投诉，同一售后同时最多一笔未结束投诉。
     * 历史订单投诉继续保留；投诉处理及裁决不直接修改售后或触发退款。
     *
     * @param orderComplaintDTO 交易投诉信息
     * @return 添加结果
     */
    OrderComplaint addOrderComplain(OrderComplaintDTO orderComplaintDTO);

    /**
     * 更新交易投诉
     *
     * @param orderComplainVO 交易投诉信息
     * @return 更新结果
     */
    boolean updateOrderComplain(OrderComplaintVO orderComplainVO);

    /**
     * 修改交易投诉状态
     *
     * @param operationParam 操作参数
     * @return 修改的交易投诉
     */
    OrderComplaint updateOrderComplainByStatus(OrderComplaintOperationParams operationParam);

    /**
     * 待处理投诉数量
     *
     * @return 待处理投诉数量
     */
    long waitComplainNum();

    /**
     * 取消交易投诉
     *
     * @param id 交易投诉ID
     * @return 操作状态
     */
    boolean cancel(String id);

    /**
     * 店铺申诉
     *
     * @param storeAppealVO 店铺申诉参数
     * @return 操作状态
     */
    boolean appeal(StoreAppealVO storeAppealVO);
}
