package cn.lili.modules.member.service;

import cn.lili.modules.member.entity.dos.MemberNotice;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.io.Serializable;
import java.util.Collection;
import java.util.List;

/**
 * 客户站内信业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:44 下午
 */
public interface MemberNoticeService {

    /**
     * 根据主键查询站内信
     *
     * @param id 主键
     * @return 站内信
     */
    MemberNotice getById(Serializable id);

    /**
     * 无条件分页查询站内信
     *
     * @param page 分页对象
     * @return 站内信分页结果
     */
    <E extends IPage<MemberNotice>> E page(E page);

    /**
     * 分页查询站内信
     *
     * @param page         分页对象
     * @param queryWrapper 查询条件
     * @return 站内信分页结果
     */
    <E extends IPage<MemberNotice>> E page(E page, Wrapper<MemberNotice> queryWrapper);

    /**
     * 批量删除站内信
     *
     * @param idList 主键集合
     * @return 是否成功
     */
    boolean removeByIds(Collection<?> idList);

    /**
     * 批量保存站内信
     *
     * @param entityList 站内信集合
     * @return 是否成功
     */
    boolean saveBatch(Collection<MemberNotice> entityList);

    /**
     * 批量标记站内信已读
     *
     * @param ids 站内信ID列表
     * @return 是否更新成功
     */
    boolean read(List<String> ids);

    /**
     * 标记指定会员的全部站内信已读
     *
     * @param memberId 会员ID
     * @return 是否更新成功
     */
    boolean readAll(String memberId);

    /**
     * 删除指定会员的全部站内信
     *
     * @param memberId 会员ID
     * @return 是否删除成功
     */
    boolean removeAll(String memberId);
}
