package cn.lili.modules.member.service;

import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.member.entity.dos.MemberNoticeSenter;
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
public interface MemberNoticeSenterService {

    /**
     * 根据主键查询客户消息发送记录
     *
     * @param id 主键
     * @return 发送记录
     */
    MemberNoticeSenter getById(Serializable id);

    /**
     * 查询全部客户消息发送记录
     *
     * @return 发送记录列表
     */
    List<MemberNoticeSenter> list();

    /**
     * 批量删除客户消息发送记录
     *
     * @param idList 主键集合
     * @return 是否成功
     */
    boolean removeByIds(Collection<?> idList);

    /**
     * 自定义保存方法
     *
     * @param memberNoticeSenter 客户消息
     * @return 操作状态
     */
    boolean customSave(MemberNoticeSenter memberNoticeSenter);

    /**
     * 客户消息分页查询
     *
     * @param entity 查询实体
     * @param searchVO 查询条件（时间范围等）
     * @param pageVO 分页参数
     * @return 分页结果
     */
    IPage<MemberNoticeSenter> getByPage(MemberNoticeSenter entity, SearchVO searchVO, PageVO pageVO);

}
