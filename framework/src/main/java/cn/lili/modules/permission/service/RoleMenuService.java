package cn.lili.modules.permission.service;

import cn.lili.modules.permission.entity.dos.RoleMenu;

import java.util.List;

/**
 * 角色菜单接口
 *
 * @author Chopper
 * @since 2020/11/22 11:43
 */
public interface RoleMenuService {

    /**
     * 通过角色获取菜单权限列表
     *
     * @param roleId 角色 ID
     * @return 角色菜单关联列表
     */
    List<RoleMenu> findByRoleId(String roleId);

    /**
     * 更新某角色拥有的菜单
     *
     * @param roleId    角色 ID
     * @param roleMenus 角色菜单列表
     */
    void updateRoleMenu(String roleId, List<RoleMenu> roleMenus);

    /**
     * 根据角色id删除数据
     *
     * @param roleId 角色 ID
     */
    void deleteRoleMenu(String roleId);

    /**
     * 根据角色id集合批量删除数据
     *
     * @param roleId 角色 ID 集合
     */
    void deleteRoleMenu(List<String> roleId);

    /**
     * 统计绑定指定菜单集合的角色关联数
     *
     * @param menuIds 菜单 ID 集合
     * @return 关联数量
     */
    long countByMenuIds(List<String> menuIds);
}