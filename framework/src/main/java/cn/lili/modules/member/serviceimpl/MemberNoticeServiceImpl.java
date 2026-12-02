package cn.lili.modules.member.serviceimpl;

import cn.lili.modules.member.entity.dos.MemberNotice;
import cn.lili.modules.member.mapper.MemberNoticeMapper;
import cn.lili.modules.member.service.MemberNoticeService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.UpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.io.Serializable;
import java.util.Collection;
import java.util.List;

/**
 * 客户站内信业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:44 下午
 */
@Service
@RequiredArgsConstructor
public class MemberNoticeServiceImpl implements MemberNoticeService {

    /** 客户站内信数据访问层 */
    private final MemberNoticeMapper memberNoticeMapper;

    @Override
    public MemberNotice getById(Serializable id) {
        return memberNoticeMapper.selectById(id);
    }

    @Override
    public <E extends IPage<MemberNotice>> E page(E page) {
        return memberNoticeMapper.selectPage(page, Wrappers.emptyWrapper());
    }

    @Override
    public <E extends IPage<MemberNotice>> E page(E page, Wrapper<MemberNotice> queryWrapper) {
        return memberNoticeMapper.selectPage(page, queryWrapper);
    }

    @Override
    public boolean removeByIds(Collection<?> idList) {
        if (idList == null || idList.isEmpty()) {
            return true;
        }
        return memberNoticeMapper.deleteBatchIds(idList) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveBatch(Collection<MemberNotice> entityList) {
        if (entityList == null || entityList.isEmpty()) {
            return true;
        }
        for (MemberNotice entity : entityList) {
            memberNoticeMapper.insert(entity);
        }
        return true;
    }

    @Override
    public boolean read(List<String> ids) {
        UpdateWrapper<MemberNotice> updateWrapper = new UpdateWrapper<>();
        updateWrapper.in("id", ids);
        updateWrapper.set("is_read", true);
        return memberNoticeMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public boolean readAll(String memberId) {
        UpdateWrapper<MemberNotice> updateWrapper = new UpdateWrapper<>();
        updateWrapper.eq("member_id", memberId);
        updateWrapper.set("is_read", true);
        return memberNoticeMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public boolean removeAll(String memberId) {
        QueryWrapper<MemberNotice> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("member_id", memberId);
        return memberNoticeMapper.delete(queryWrapper) > 0;
    }
}
