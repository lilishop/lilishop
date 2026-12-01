package cn.lili.modules.permission.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.permission.entity.dos.Role;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;

import java.util.List;

/**
 * 角色业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:45 下午
 */
public interface RoleService {

    /**
     * 查询全部角色列表
     *
     * @return 角色列表
     */
    List<Role> list();

    /**
     * 新增角色
     *
     * @param role 角色实体
     * @return 是否保存成功
     */
    boolean save(Role role);

    /**
     * 按主键更新角色
     *
     * @param role 角色实体
     * @return 是否更新成功
     */
    boolean updateById(Role role);

    /**
     * 获取默认角色
     *
     * @param defaultRole 是否默认角色
     * @return 默认角色列表
     */
    List<Role> findByDefaultRole(Boolean defaultRole);

    /**
     * 批量删除角色
     *
     * @param roleIds 角色 ID 集合
     */
    void deleteRoles(List<String> roleIds);

    /**
     * 角色分页查询
     *
     * @param pageVO 分页参数
     * @param role   查询参数
     * @return 分页结果
     */
    Page<Role> getRolePage(PageVO pageVO, Role role);
}
