package cn.lili.modules.permission.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.permission.entity.dos.RoleMenu;
import cn.lili.modules.permission.mapper.RoleMenuMapper;
import cn.lili.modules.permission.service.RoleMenuService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 角色菜单业务层实现
 *
 * @author Chopper
 * @since 2020/11/22 11:43
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class RoleMenuServiceImpl implements RoleMenuService {

    /** 角色菜单数据访问层 */
    private final RoleMenuMapper roleMenuMapper;
    /** 缓存服务 */
    private final Cache<Object> cache;

    @Override
    public List<RoleMenu> findByRoleId(String roleId) {
        return roleMenuMapper.selectList(Wrappers.<RoleMenu>lambdaQuery()
                .eq(RoleMenu::getRoleId, roleId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateRoleMenu(String roleId, List<RoleMenu> roleMenus) {
        try {
            //删除角色已经绑定的菜单
            this.deleteRoleMenu(roleId);
            //重新保存角色菜单关系
            if (roleMenus != null && !roleMenus.isEmpty()) {
                roleMenuMapper.insert(roleMenus);
            }

            cache.vagueDel(CachePrefix.USER_MENU.getPrefix(UserEnums.MANAGER));
            cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.MANAGER));
        } catch (Exception e) {
            log.error("修改用户权限错误", e);
        }
    }

    @Override
    public void deleteRoleMenu(String roleId) {
        cache.vagueDel(CachePrefix.USER_MENU.getPrefix(UserEnums.MANAGER));
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.MANAGER));
        roleMenuMapper.delete(Wrappers.<RoleMenu>lambdaQuery()
                .eq(RoleMenu::getRoleId, roleId));
    }

    @Override
    public void deleteRoleMenu(List<String> roleId) {
        if (roleId == null || roleId.isEmpty()) {
            return;
        }
        cache.vagueDel(CachePrefix.USER_MENU.getPrefix(UserEnums.MANAGER));
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.MANAGER));
        roleMenuMapper.delete(Wrappers.<RoleMenu>lambdaQuery()
                .in(RoleMenu::getRoleId, roleId));
    }

    @Override
    public long countByMenuIds(List<String> menuIds) {
        if (menuIds == null || menuIds.isEmpty()) {
            return 0L;
        }
        return roleMenuMapper.selectCount(Wrappers.<RoleMenu>lambdaQuery()
                .in(RoleMenu::getMenuId, menuIds));
    }
}