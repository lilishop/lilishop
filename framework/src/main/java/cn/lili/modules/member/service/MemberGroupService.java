package cn.lili.modules.member.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.MemberGroup;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.io.Serializable;

/**
 * 客户分组业务接口。
 */
public interface MemberGroupService {

    /**
     * 根据主键查询客户分组。
     *
     * @param id 分组主键
     * @return 客户分组
     */
    MemberGroup getById(Serializable id);

    /**
     * 新增人工分组前规范名称并校验平台内未删除分组唯一性。
     *
     * @param entity 客户分组实体
     * @return 是否保存成功
     */
    boolean save(MemberGroup entity);

    /**
     * 修改人工分组前锁定记录、规范名称并校验除自身外的名称唯一性。
     *
     * @param entity 客户分组实体
     * @return 是否更新成功
     */
    boolean updateById(MemberGroup entity);

    /**
     * 删除人工分组前锁定分组并校验规则、客户和运营任务依赖。
     *
     * @param id li_member_group 主键
     * @return 是否成功逻辑删除
     */
    boolean removeById(Serializable id);

    /**
     * 按分组名称模糊分页查询客户分组。
     *
     * @param page      分页参数
     * @param groupName 分组名称关键词（可选）
     * @return 分组分页结果
     */
    IPage<MemberGroup> pageByName(PageVO page, String groupName);
}
