package cn.lili.modules.member.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.StoreRole;
import cn.lili.modules.member.mapper.StoreRoleMapper;
import cn.lili.modules.member.service.StoreClerkRoleService;
import cn.lili.modules.member.service.StoreDepartmentRoleService;
import cn.lili.modules.member.service.StoreMenuRoleService;
import cn.lili.modules.member.service.StoreRoleService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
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
@Transactional(rollbackFor = Exception.class)
public class StoreRoleServiceImpl implements StoreRoleService {

    /** 店铺角色数据访问层 */
    private final StoreRoleMapper storeRoleMapper;

    /** 部门角色服务 */
    private final StoreDepartmentRoleService storeDepartmentRoleService;

    /** 店员角色服务 */
    private final StoreClerkRoleService storeClerkRoleService;

    /** 店铺菜单角色服务 */
    private final StoreMenuRoleService storeMenuRoleService;

    /** 缓存服务 */
    private final Cache cache;

    @Override
    public List<StoreRole> list(Wrapper<StoreRole> queryWrapper) {
        return storeRoleMapper.selectList(queryWrapper);
    }

    @Override
    public List<StoreRole> findByDefaultRole(Boolean defaultRole) {
        QueryWrapper<StoreRole> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("default_role", true);
        return storeRoleMapper.selectList(queryWrapper);
    }

    @Override
    public void deleteRoles(List<String> roleIds) {
        // 校验是否为当前店铺
        QueryWrapper<StoreRole> roleWrapper = new QueryWrapper<>();
        roleWrapper.in("id", roleIds);
        List<StoreRole> roles = storeRoleMapper.selectList(roleWrapper);
        roles.forEach(role -> {
            if (!role.getStoreId().equals(UserContext.requireCurrentStoreId())) {
                throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
            }
        });
        // 校验是否绑定店铺部门
        if (storeDepartmentRoleService.count(new QueryWrapper<cn.lili.modules.member.entity.dos.StoreDepartmentRole>().in("role_id", roleIds)) > 0) {
            throw new ServiceException(ResultCode.PERMISSION_DEPARTMENT_ROLE_ERROR);
        }
        // 校验是否绑定店员
        if (storeClerkRoleService.count(new QueryWrapper<cn.lili.modules.member.entity.dos.StoreClerkRole>().in("role_id", roleIds)) > 0) {
            throw new ServiceException(ResultCode.PERMISSION_USER_ROLE_ERROR);
        }
        // 删除角色
        storeRoleMapper.deleteBatchIds(roleIds);
        // 删除角色与菜单关联
        storeMenuRoleService.remove(new QueryWrapper<cn.lili.modules.member.entity.dos.StoreMenuRole>().in("role_id", roleIds));
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.STORE));
        cache.vagueDel(CachePrefix.STORE_USER_MENU.getPrefix());
    }

    @Override
    public Boolean update(StoreRole storeRole) {
        StoreRole storeRoleTemp = storeRoleMapper.selectById(storeRole.getId());
        // 校验店铺角色是否存在
        if (storeRoleTemp == null) {
            throw new ServiceException(ResultCode.PERMISSION_ROLE_NOT_FOUND_ERROR);
        }
        // 校验店铺角色是否属于当前店铺
        if (!storeRoleTemp.getStoreId().equals(UserContext.requireCurrentStoreId())) {
            throw new ServiceException(ResultCode.PERMISSION_ROLE_NOT_FOUND_ERROR);
        }
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.STORE));
        cache.vagueDel(CachePrefix.STORE_USER_MENU.getPrefix());
        return storeRoleMapper.updateById(storeRole) > 0;
    }

    @Override
    public Boolean saveStoreRole(StoreRole storeRole) {
        storeRole.setStoreId(UserContext.requireCurrentStoreId());
        return storeRoleMapper.insert(storeRole) > 0;
    }

    @Override
    public List<StoreRole> list(List<String> ids) {
        QueryWrapper<StoreRole> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("store_id", UserContext.requireCurrentStoreId());
        queryWrapper.in("id", ids);
        return storeRoleMapper.selectList(queryWrapper);
    }

    @Override
    public Page<StoreRole> getRolePage(PageVO pageVO, StoreRole storeRole) {
        return storeRoleMapper.selectPage(PageUtil.initPage(pageVO), PageUtil.initWrapper(storeRole));
    }
}
