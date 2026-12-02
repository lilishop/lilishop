package cn.lili.modules.member.service;

import cn.lili.modules.member.entity.dos.StoreClerkRole;
import com.baomidou.mybatisplus.core.conditions.Wrapper;

import java.util.Collection;
import java.util.List;

/**
 * 店铺店员角色业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:46 下午
 */
public interface StoreClerkRoleService {

    /**
     * 按条件统计店员角色关联数量
     *
     * @param queryWrapper 查询条件
     * @return 记录数
     */
    long count(Wrapper<StoreClerkRole> queryWrapper);

    /**
     * 按条件删除店员角色关联
     *
     * @param queryWrapper 删除条件
     * @return 是否成功
     */
    boolean remove(Wrapper<StoreClerkRole> queryWrapper);

    /**
     * 批量保存店员角色关联
     *
     * @param entityList 店员角色集合
     * @return 是否成功
     */
    boolean saveBatch(Collection<StoreClerkRole> entityList);

    /**
     * 根据用户查看拥有的角色
     *
     * @param clerkId 店员id
     * @return
     */
    List<StoreClerkRole> listByUserId(String clerkId);

    /**
     * 根据店员id查看角色
     *
     * @param clerkId 店员id
     * @return
     */
    List<String> listId(String clerkId);

    /**
     * 更新用户拥有的角色
     *
     * @param clerkId         店员id
     * @param storeClerkRoles 角色权限
     */
    void updateClerkRole(String clerkId, List<StoreClerkRole> storeClerkRoles);


}
