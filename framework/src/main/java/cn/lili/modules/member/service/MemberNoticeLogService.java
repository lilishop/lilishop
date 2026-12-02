package cn.lili.modules.member.service;

import cn.lili.modules.member.entity.dos.MemberNoticeLog;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.io.Serializable;
import java.util.Collection;
import java.util.List;

/**
 * 客户消息业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:44 下午
 */
public interface MemberNoticeLogService {

    /**
     * 根据主键查询客户消息日志
     *
     * @param id 主键
     * @return 客户消息日志
     */
    MemberNoticeLog getById(Serializable id);

    /**
     * 查询全部客户消息日志
     *
     * @return 客户消息日志列表
     */
    List<MemberNoticeLog> list();

    /**
     * 无条件分页查询客户消息日志
     *
     * @param page 分页对象
     * @return 分页结果
     */
    <E extends IPage<MemberNoticeLog>> E page(E page);

    /**
     * 分页查询客户消息日志
     *
     * @param page         分页对象
     * @param queryWrapper 查询条件
     * @return 分页结果
     */
    <E extends IPage<MemberNoticeLog>> E page(E page, Wrapper<MemberNoticeLog> queryWrapper);

    /**
     * 新增或更新客户消息日志
     *
     * @param entity 客户消息日志实体
     * @return 是否成功
     */
    boolean saveOrUpdate(MemberNoticeLog entity);

    /**
     * 批量删除客户消息日志
     *
     * @param idList 主键集合
     * @return 是否成功
     */
    boolean removeByIds(Collection<?> idList);
}