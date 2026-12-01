package cn.lili.modules.permission.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.permission.entity.dos.UserRole;
import cn.lili.modules.permission.mapper.UserRoleMapper;
import cn.lili.modules.permission.service.UserRoleService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.List;

/**
 * 用户权限业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:52 下午
 */
@Service
@RequiredArgsConstructor
public class UserRoleServiceImpl implements UserRoleService {

    /** 用户角色数据访问层 */
    private final UserRoleMapper userRoleMapper;
    /** 缓存服务 */
    private final Cache<Object> cache;

    @Override
    public UserRole getById(String id) {
        return userRoleMapper.selectById(id);
    }

    @Override
    public List<UserRole> listByUserId(String userId) {
        return userRoleMapper.selectList(Wrappers.<UserRole>lambdaQuery()
                .eq(UserRole::getUserId, userId));
    }

    @Override
    public List<String> listId(String userId) {
        List<UserRole> userRoleList = this.listByUserId(userId);
        List<String> strings = new ArrayList<>();
        userRoleList.forEach(item -> strings.add(item.getRoleId()));
        return strings;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateUserRole(String userId, List<UserRole> userRoles) {
        userRoleMapper.delete(Wrappers.<UserRole>lambdaQuery()
                .eq(UserRole::getUserId, userId));

        if (userRoles != null && !userRoles.isEmpty()) {
            userRoleMapper.insert(userRoles);
        }
        cache.vagueDel(CachePrefix.USER_MENU.getPrefix(UserEnums.MANAGER));
        cache.vagueDel(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.MANAGER));
    }

    @Override
    public void deleteByUserId(String userId) {
        userRoleMapper.delete(Wrappers.<UserRole>lambdaQuery()
                .eq(UserRole::getUserId, userId));
    }

    @Override
    public void deleteByUserIds(List<String> userIds) {
        if (userIds == null || userIds.isEmpty()) {
            return;
        }
        userRoleMapper.delete(Wrappers.<UserRole>lambdaQuery()
                .in(UserRole::getUserId, userIds));
    }

    @Override
    public long countByRoleIds(List<String> roleIds) {
        if (roleIds == null || roleIds.isEmpty()) {
            return 0L;
        }
        return userRoleMapper.selectCount(Wrappers.<UserRole>lambdaQuery()
                .in(UserRole::getRoleId, roleIds));
    }
}
