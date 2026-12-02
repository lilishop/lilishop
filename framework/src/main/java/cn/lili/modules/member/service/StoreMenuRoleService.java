package cn.lili.modules.member.service;

import cn.lili.modules.member.entity.dos.StoreMenuRole;
import cn.lili.modules.member.entity.vo.StoreUserMenuVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;

import java.util.List;

/**
 * 角色菜单接口
 *
 * @author Chopper
 * @since 2020/11/22 11:43
 */
public interface StoreMenuRoleService {

    /**
     * 按条件统计角色菜单关联数量
     *
     * @param queryWrapper 查询条件
     * @return 记录数
     */
    long count(Wrapper<StoreMenuRole> queryWrapper);

    /**
     * 按条件删除角色菜单关联
     *
     * @param queryWrapper 删除条件
     * @return 是否成功
     */
    boolean remove(Wrapper<StoreMenuRole> queryWrapper);

    /**
     * 通过角色获取菜单权限列表
     *
     * @param roleId
     * @return
     */
    List<StoreMenuRole> findByRoleId(String roleId);


    /**
     * 根据角色集合获取拥有的菜单具体权限
     *
     * @param clerkId
     * @return
     */
    List<StoreUserMenuVO> findAllMenu(String clerkId,String memberId);


    /**
     * 更新某角色拥有到菜单
     *
     * @param roleId    角色id
     * @param roleMenus
     */
    void updateRoleMenu(String roleId, List<StoreMenuRole> roleMenus);

    /**
     * 根据角色id 删除数据
     *
     * @param roleId
     */
    void delete(String roleId);

    /**
     * 根据角色id 删除数据
     *
     * @param roleId
     */
    void delete(List<String> roleId);

}