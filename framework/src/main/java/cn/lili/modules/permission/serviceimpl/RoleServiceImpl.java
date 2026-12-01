package cn.lili.modules.permission.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.permission.entity.dos.Role;
import cn.lili.modules.permission.mapper.RoleMapper;
import cn.lili.modules.permission.service.DepartmentRoleService;
import cn.lili.modules.permission.service.RoleMenuService;
import cn.lili.modules.permission.service.RoleService;
import cn.lili.modules.permission.service.UserRoleService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 角色业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:50 下午
 */
@Service
@RequiredArgsConstructor
public class RoleServiceImpl implements RoleService {

    /** 角色数据访问层 */
    private final RoleMapper roleMapper;
    /** 部门角色关联服务 */
    private final DepartmentRoleService departmentRoleService;
    /** 用户角色关联服务 */
    private final UserRoleService userRoleService;
    /** 角色菜单关联服务 */
    private final RoleMenuService roleMenuService;
    /** 缓存服务 */
    private final Cache<Object> cache;

    @Override
    public List<Role> list() {
        return roleMapper.selectList(null);
    }

    @Override
    public boolean save(Role role) {
        return roleMapper.insert(role) > 0;
    }

    @Override
    public boolean updateById(Role role) {
        return roleMapper.updateById(role) > 0;
    }

    @Override
    public List<Role> findByDefaultRole(Boolean defaultRole) {
        return roleMapper.selectList(Wrappers.<Role>lambdaQuery()
                .eq(Role::getDefaultRole, true));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void deleteRoles(List<String> roleIds) {
        if (departmentRoleService.countByRoleIds(roleIds) > 0) {
            throw new ServiceException(ResultCode.PERMISSION_DEPARTMENT_ROLE_ERROR);
        }
        if (userRoleService.countByRoleIds(roleIds) > 0) {
            throw new ServiceException(ResultCode.PERMISSION_USER_ROLE_ERROR);
        }
        //删除角色
        roleMapper.deleteByIds(roleIds);
        //删除角色与菜单关联
        roleMenuService.deleteRoleMenu(roleIds);
        cache.vagueDel(CachePrefix.USER_MENU.getPrefix(UserEnums.MANAGER));
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.MANAGER));
    }

    @Override
    public Page<Role> getRolePage(PageVO pageVO, Role role) {
        return roleMapper.selectPage(PageUtil.initPage(pageVO), PageUtil.initWrapper(role));
    }
}
