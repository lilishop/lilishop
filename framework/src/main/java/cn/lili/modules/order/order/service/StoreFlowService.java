package cn.lili.modules.order.order.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.dto.StoreFlowQueryDTO;
import cn.lili.modules.store.entity.dos.Bill;
import cn.lili.modules.store.entity.dto.BillSearchParams;
import cn.lili.modules.store.entity.vos.StoreFlowPayDownloadVO;
import cn.lili.modules.store.entity.vos.StoreFlowRefundDownloadVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;

/**
 * 商家订单流水业务层
 *
 * @author Chopper
 * @since 2020/11/17 7:37 下午
 */
public interface StoreFlowService {

    /**
     * 按条件统计商家流水数量
     *
     * @param queryWrapper 查询条件
     * @return 记录数
     */
    long count(Wrapper<StoreFlow> queryWrapper);

    /**
     * 按条件分页查询商家流水
     *
     * @param page         分页对象
     * @param queryWrapper 查询条件
     * @return 分页结果
     */
    IPage<StoreFlow> page(IPage<StoreFlow> page, Wrapper<StoreFlow> queryWrapper);

    /**
     * 按条件更新商家流水
     *
     * @param updateWrapper 更新条件
     * @return 是否更新成功
     */
    boolean update(Wrapper<StoreFlow> updateWrapper);

    /**
     * 支付订单
     *
     * @param orderSn 订单编号
     */
    void payOrder(String orderSn);

    /**
     * 支付订单
     *
     * @param order 订单实体
     */
    void payOrder(Order order);

    /**
     * 订单取消
     *
     * @param orderSn 订单编号
     */
    void orderCancel(String orderSn);

    /**
     * 订单取消
     *
     * @param order 订单实体
     */
    void orderCancel(Order order);

    /**
     * 订单退款
     *
     * @param afterSale 售后单
     */
    void refundOrder(AfterSale afterSale);

    /**
     * 获取商家流水
     *
     * @param storeFlowQueryDTO 查询参数
     * @return 返回分页
     */
    IPage<StoreFlow> getStoreFlow(StoreFlowQueryDTO storeFlowQueryDTO);

    /**
     * 根据参数查询一条数据
     *
     * @param storeFlowQueryDTO 查询参数
     * @return 商家流水
     */
    StoreFlow queryOne(StoreFlowQueryDTO storeFlowQueryDTO);

    /**
     * 获取结算单的入账流水
     *
     * @param storeFlowQueryDTO 查询条件
     * @return 入账流水
     */
    List<StoreFlowPayDownloadVO> getStoreFlowPayDownloadVO(StoreFlowQueryDTO storeFlowQueryDTO);

    /**
     * 获取结算单的退款流水
     *
     * @param storeFlowQueryDTO 查询条件
     * @return 退款流水
     */
    List<StoreFlowRefundDownloadVO> getStoreFlowRefundDownloadVO(StoreFlowQueryDTO storeFlowQueryDTO);

    /**
     * 根据结算单ID获取商家流水
     *
     * @param id     结算单ID
     * @param type   类型
     * @param pageVO 分页
     * @return 商家流水
     */
    IPage<StoreFlow> getStoreFlow(String id, String type, PageVO pageVO);

    /**
     * 根据结算单ID获取分销流水
     *
     * @param id     结算单ID
     * @param pageVO 分页
     * @return 商家流水
     */
    IPage<StoreFlow> getDistributionFlow(String id, PageVO pageVO);

    /**
     * 获取店铺流水
     *
     * @param storeFlowQueryDTO 店铺流水查询参数
     * @return 商家流水集合
     */
    List<StoreFlow> listStoreFlow(StoreFlowQueryDTO storeFlowQueryDTO);

    /**
     * 对待完结订单先完成分销、再赠送购物积分，并推进本批成功流水的分账状态；失败保留待处理状态。
     */
    void updateProfitSharingStatus();

    /**
     * 获取退款的流水
     *
     * @param searchParams 账单查询参数
     * @return 退款账单汇总
     */
    Bill getRefundBill(BillSearchParams searchParams);

    /**
     * 获取订单的流水
     *
     * @param searchParams 账单查询参数
     * @return 订单账单汇总
     */
    Bill getOrderBill(BillSearchParams searchParams);
}
