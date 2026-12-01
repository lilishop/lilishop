package cn.lili.modules.payment.service;

import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.payment.entity.RefundLog;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * 退款日志 业务层
 *
 * @author Chopper
 * @since 2020-12-19 09:25
 */
public interface RefundLogService {

    /**
     * 根据 ID 查询退款日志
     *
     * @param id 退款日志 ID
     * @return 退款日志，不存在时返回 null
     */
    RefundLog getById(String id);

    /**
     * 新增退款日志
     *
     * @param refundLog 退款日志实体
     * @return 是否保存成功
     */
    boolean save(RefundLog refundLog);

    /**
     * 新增或更新退款日志
     *
     * @param refundLog 退款日志实体
     * @return 是否保存成功
     */
    boolean saveOrUpdate(RefundLog refundLog);

    /**
     * 按条件统计退款日志数量
     *
     * @param queryWrapper 查询条件
     * @return 符合条件的记录数
     */
    long count(Wrapper<RefundLog> queryWrapper);

    /**
     * 按条件查询单条退款日志
     *
     * @param queryWrapper 查询条件
     * @return 退款日志，不存在时返回 null
     */
    RefundLog getOne(Wrapper<RefundLog> queryWrapper);

    /**
     * 根据售后sn查询退款日志
     *
     * @param sn 售后单号
     * @return 退款日志
     */
    RefundLog queryByAfterSaleSn(String sn);

    /**
     * 退款日志分页查询
     *
     * @param entity   查询参数
     * @param searchVO 查询条件
     * @param pageVO   分页参数
     * @return 分页结果
     */
    IPage<RefundLog> getByPage(RefundLog entity, SearchVO searchVO, PageVO pageVO);
}
