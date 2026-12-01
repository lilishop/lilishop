package cn.lili.modules.permission.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.permission.entity.dos.DepartmentRole;
import cn.lili.modules.permission.mapper.DepartmentRoleMapper;
import cn.lili.modules.permission.service.DepartmentRoleService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 部门角色业务层实现
 *
 * @author Chopper
 * @since 2020/11/22 12:08
 */
@Service
@RequiredArgsConstructor
public class DepartmentRoleServiceImpl implements DepartmentRoleService {

    /** 部门角色数据访问层 */
    private final DepartmentRoleMapper departmentRoleMapper;
    /** 缓存服务 */
    private final Cache<Object> cache;

    @Override
    public List<DepartmentRole> listByDepartmentId(String departmentId) {
        return departmentRoleMapper.selectList(Wrappers.<DepartmentRole>lambdaQuery()
                .eq(DepartmentRole::getDepartmentId, departmentId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateByDepartmentId(String departmentId, List<DepartmentRole> departmentRoles) {
        departmentRoleMapper.delete(Wrappers.<DepartmentRole>lambdaQuery()
                .eq(DepartmentRole::getDepartmentId, departmentId));

        if (departmentRoles != null && !departmentRoles.isEmpty()) {
            departmentRoleMapper.insert(departmentRoles);
        }
        cache.vagueDel(CachePrefix.USER_MENU.getPrefix(UserEnums.MANAGER));
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.MANAGER));
    }

    @Override
    public void deleteByDepartment(List<String> ids) {
        departmentRoleMapper.delete(Wrappers.<DepartmentRole>lambdaQuery()
                .in(DepartmentRole::getDepartmentId, ids));
        cache.vagueDel(CachePrefix.USER_MENU.getPrefix(UserEnums.MANAGER));
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.MANAGER));
    }

    @Override
    public long countByRoleIds(List<String> roleIds) {
        if (roleIds == null || roleIds.isEmpty()) {
            return 0L;
        }
        return departmentRoleMapper.selectCount(Wrappers.<DepartmentRole>lambdaQuery()
                .in(DepartmentRole::getRoleId, roleIds));
    }
}