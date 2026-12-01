package cn.lili.modules.order.trade.service;

import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.order.trade.entity.dos.OrderLog;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;
import java.util.List;

/**
 * 订单日志业务层
 *
 * @author Chopper
 * @since 2020-02-25 14:10:16
 */
public interface OrderLogService {

    /**
     * 根据主键查询订单日志
     *
     * @param id 主键ID
     * @return 订单日志
     */
    OrderLog getById(String id);

    /**
     * 保存订单日志
     *
     * @param entity 订单日志
     * @return 是否保存成功
     */
    boolean save(OrderLog entity);

    /**
     * 批量保存订单日志
     *
     * @param entities 订单日志集合
     * @return 是否保存成功
     */
    boolean saveBatch(Collection<OrderLog> entities);

    /**
     * 根据订单编号获取订单日志列表
     *
     * @param orderSn 订单编号
     * @return 订单日志列表
     */
    List<OrderLog> getOrderLog(String orderSn);

    /**
     * 订单日志分页查询
     *
     * @param entity   查询参数
     * @param searchVO 查询条件
     * @param pageVO   分页参数
     * @return 分页结果
     */
    IPage<OrderLog> getByPage(OrderLog entity, SearchVO searchVO, PageVO pageVO);
}
