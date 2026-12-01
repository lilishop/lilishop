package cn.lili.modules.permission.service;

import cn.lili.modules.permission.entity.dos.UserRole;

import java.util.List;

/**
 * 管理员角色关联业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:46 下午
 */
public interface UserRoleService {

    /**
     * 按主键查询用户角色关联
     *
     * @param id 主键 ID
     * @return 用户角色关联
     */
    UserRole getById(String id);

    /**
     * 根据用户查看拥有的角色
     *
     * @param userId 用户 ID
     * @return 用户角色列表
     */
    List<UserRole> listByUserId(String userId);

    /**
     * 根据用户查看拥有的角色 ID 集合
     *
     * @param userId 用户 ID
     * @return 角色 ID 列表
     */
    List<String> listId(String userId);

    /**
     * 更新用户拥有的角色
     *
     * @param userId    用户 ID
     * @param userRoles 角色权限列表
     */
    void updateUserRole(String userId, List<UserRole> userRoles);

    /**
     * 按用户 ID 删除用户角色关联
     *
     * @param userId 用户 ID
     */
    void deleteByUserId(String userId);

    /**
     * 按用户 ID 集合批量删除用户角色关联
     *
     * @param userIds 用户 ID 集合
     */
    void deleteByUserIds(List<String> userIds);

    /**
     * 统计绑定指定角色集合的用户关联数
     *
     * @param roleIds 角色 ID 集合
     * @return 关联数量
     */
    long countByRoleIds(List<String> roleIds);
}
