package cn.lili.modules.permission.service;

import cn.lili.modules.permission.entity.dos.DepartmentRole;

import java.util.List;

/**
 * 部门角色业务层
 *
 * @author Chopper
 * @since 2020/11/22 12:08
 */
public interface DepartmentRoleService {

    /**
     * 根据部门获取角色集合
     *
     * @param departmentId 部门 ID
     * @return 部门角色关联列表
     */
    List<DepartmentRole> listByDepartmentId(String departmentId);

    /**
     * 更新部门角色关联
     *
     * @param departmentId    部门 ID
     * @param departmentRoles 部门角色列表
     */
    void updateByDepartmentId(String departmentId, List<DepartmentRole> departmentRoles);

    /**
     * 根据部门id删除部门与角色关联
     *
     * @param ids 部门 ID 集合
     */
    void deleteByDepartment(List<String> ids);

    /**
     * 统计绑定指定角色集合的部门关联数
     *
     * @param roleIds 角色 ID 集合
     * @return 关联数量
     */
    long countByRoleIds(List<String> roleIds);
}