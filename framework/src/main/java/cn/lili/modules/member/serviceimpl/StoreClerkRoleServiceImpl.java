package cn.lili.modules.member.serviceimpl;

import cn.lili.modules.member.entity.dos.StoreClerkRole;
import cn.lili.modules.member.mapper.StoreClerkRoleMapper;
import cn.lili.modules.member.service.StoreClerkRoleService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;

/**
 * 用户权限业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:52 下午
 */
@Service
@RequiredArgsConstructor
@Transactional(rollbackFor = Exception.class)
public class StoreClerkRoleServiceImpl implements StoreClerkRoleService {

    /** 店铺店员角色数据访问层 */
    private final StoreClerkRoleMapper storeClerkRoleMapper;

    @Override
    public long count(Wrapper<StoreClerkRole> queryWrapper) {
        Long total = storeClerkRoleMapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }

    @Override
    public boolean remove(Wrapper<StoreClerkRole> queryWrapper) {
        return storeClerkRoleMapper.delete(queryWrapper) > 0;
    }

    @Override
    public boolean saveBatch(Collection<StoreClerkRole> entityList) {
        if (entityList == null || entityList.isEmpty()) {
            return true;
        }
        for (StoreClerkRole entity : entityList) {
            storeClerkRoleMapper.insert(entity);
        }
        return true;
    }

    @Override
    public List<StoreClerkRole> listByUserId(String clerkId) {
        QueryWrapper<StoreClerkRole> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("clerk_id", clerkId);
        return storeClerkRoleMapper.selectList(queryWrapper);
    }

    @Override
    public List<String> listId(String clerkId) {
        List<StoreClerkRole> userRoleList = this.listByUserId(clerkId);
        List<String> strings = new ArrayList<>();
        userRoleList.forEach(item -> strings.add(item.getRoleId()));
        return strings;
    }

    @Override
    public void updateClerkRole(String clerkId, List<StoreClerkRole> storeClerkRoles) {
        // 删除
        QueryWrapper<StoreClerkRole> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("clerk_id", clerkId);
        storeClerkRoleMapper.delete(queryWrapper);
        // 保存
        this.saveBatch(storeClerkRoles);
    }

}
