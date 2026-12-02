package cn.lili.modules.member.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.member.entity.dos.StoreDepartmentRole;
import cn.lili.modules.member.mapper.StoreDepartmentRoleMapper;
import cn.lili.modules.member.service.StoreDepartmentRoleService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 部门角色业务层实现
 *
 * @author Chopper
 * @since 2020/11/22 12:08
 */
@Service
@RequiredArgsConstructor
public class StoreDepartmentRoleServiceImpl implements StoreDepartmentRoleService {

    /** 店铺部门角色数据访问层 */
    private final StoreDepartmentRoleMapper storeDepartmentRoleMapper;

    /** 缓存服务 */
    private final Cache cache;

    @Override
    public long count(Wrapper<StoreDepartmentRole> queryWrapper) {
        Long total = storeDepartmentRoleMapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }

    @Override
    public List<StoreDepartmentRole> listByDepartmentId(String storeDepartmentId) {
        QueryWrapper<StoreDepartmentRole> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("department_id", storeDepartmentId);
        return storeDepartmentRoleMapper.selectList(queryWrapper);
    }

    @Override
    public void updateByDepartmentId(String storeDepartmentId, List<StoreDepartmentRole> storeDepartmentRoles) {
        if (!storeDepartmentRoles.isEmpty()) {
            QueryWrapper<StoreDepartmentRole> queryWrapper = new QueryWrapper<>();
            queryWrapper.eq("department_id", storeDepartmentId);
            storeDepartmentRoleMapper.delete(queryWrapper);
            for (StoreDepartmentRole role : storeDepartmentRoles) {
                storeDepartmentRoleMapper.insert(role);
            }
            cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.STORE));
            cache.vagueDel(CachePrefix.STORE_USER_MENU.getPrefix());
        }
    }

    @Override
    public void deleteByDepartment(List<String> ids) {
        QueryWrapper<StoreDepartmentRole> queryWrapper = new QueryWrapper<>();
        queryWrapper.in("department_id", ids);
        storeDepartmentRoleMapper.delete(queryWrapper);
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.STORE));
        cache.vagueDel(CachePrefix.STORE_USER_MENU.getPrefix());
    }
}