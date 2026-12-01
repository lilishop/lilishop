package cn.lili.modules.order.aftersale.service;

import cn.lili.modules.order.aftersale.entity.dos.AfterSaleLog;

import java.util.List;

/**
 * 订单日志业务层
 *
 * @author Chopper
 * @since 2020/11/17 7:37 下午
 */
public interface AfterSaleLogService {

    /**
     * 保存售后日志
     *
     * @param entity 售后日志
     * @return 是否保存成功
     */
    boolean save(AfterSaleLog entity);

    /**
     * 获取售后日志
     *
     * @param sn 售后编号
     * @return 售后日志列表
     */
    List<AfterSaleLog> getAfterSaleLog(String sn);
}
