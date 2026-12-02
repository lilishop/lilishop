package cn.lili.modules.member.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.modules.member.entity.dos.MemberNoticeLog;
import cn.lili.modules.member.mapper.MemberNoticeLogMapper;
import cn.lili.modules.member.service.MemberNoticeLogService;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.io.Serializable;
import java.util.Collection;
import java.util.List;

/**
 * 客户消息业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:44 下午
 */
@Service
@RequiredArgsConstructor
public class MemberNoticeLogServiceImpl implements MemberNoticeLogService {

    /** 客户消息日志数据访问层 */
    private final MemberNoticeLogMapper memberNoticeLogMapper;

    @Override
    public MemberNoticeLog getById(Serializable id) {
        return memberNoticeLogMapper.selectById(id);
    }

    @Override
    public List<MemberNoticeLog> list() {
        return memberNoticeLogMapper.selectList(Wrappers.emptyWrapper());
    }

    @Override
    public <E extends IPage<MemberNoticeLog>> E page(E page) {
        return memberNoticeLogMapper.selectPage(page, Wrappers.emptyWrapper());
    }

    @Override
    public <E extends IPage<MemberNoticeLog>> E page(E page, Wrapper<MemberNoticeLog> queryWrapper) {
        return memberNoticeLogMapper.selectPage(page, queryWrapper);
    }

    @Override
    public boolean saveOrUpdate(MemberNoticeLog entity) {
        if (CharSequenceUtil.isNotBlank(entity.getId()) && memberNoticeLogMapper.selectById(entity.getId()) != null) {
            return memberNoticeLogMapper.updateById(entity) > 0;
        }
        return memberNoticeLogMapper.insert(entity) > 0;
    }

    @Override
    public boolean removeByIds(Collection<?> idList) {
        if (idList == null || idList.isEmpty()) {
            return true;
        }
        return memberNoticeLogMapper.deleteBatchIds(idList) > 0;
    }
}