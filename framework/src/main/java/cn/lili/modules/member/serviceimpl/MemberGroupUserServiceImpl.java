package cn.lili.modules.member.serviceimpl;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.MemberGroupUser;
import cn.lili.modules.member.mapper.MemberClassificationMapper;
import cn.lili.modules.member.mapper.MemberGroupUserMapper;
import cn.lili.modules.member.service.MemberGroupUserService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;
import java.util.Map;

import static cn.lili.modules.member.classification.ClassificationRules.ids;
import static cn.lili.modules.member.classification.ClassificationRules.require;

/**
 * 人工分组关系维护服务，客户可属于多个分组，组内关系唯一；移除后再次加入复用历史关联。
 */
@Service
@RequiredArgsConstructor
public class MemberGroupUserServiceImpl implements MemberGroupUserService {

    /** 客户分组关系数据访问层 */
    private final MemberGroupUserMapper memberGroupUserMapper;

    /** 客户分类查询数据访问层 */
    private final MemberClassificationMapper classificationMapper;

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateGroupUsers(String groupId, List<String> memberIds) {
        require(classificationMapper.one("SELECT id FROM li_member_group WHERE id=? AND delete_flag=0 FOR UPDATE", groupId) != null,
                "分组不存在");
        if (memberIds == null || memberIds.isEmpty()) {
            return true;
        }
        for (String memberId : ids(memberIds)) {
            require(classificationMapper.count("SELECT COUNT(*) FROM li_member WHERE id=? AND delete_flag=0", memberId) == 1,
                    "客户不存在");
            upsertRelation(groupId, memberId);
        }
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateUserGroups(String memberId, List<String> groupIds) {
        require(classificationMapper.one("SELECT id FROM li_member WHERE id=? AND delete_flag=0 FOR UPDATE", memberId) != null,
                "客户不存在");
        List<String> targets = groupIds == null || groupIds.isEmpty() ? List.of() : ids(groupIds);
        for (String groupId : targets.stream().sorted().toList()) {
            require(classificationMapper.one("SELECT id FROM li_member_group WHERE id=? AND delete_flag=0 FOR UPDATE", groupId) != null,
                    "分组不存在");
        }
        memberGroupUserMapper.delete(new QueryWrapper<MemberGroupUser>().eq("member_id", memberId));
        for (String groupId : targets) {
            upsertRelation(groupId, memberId);
        }
        return true;
    }

    @Override
    public long countByGroupId(String groupId) {
        QueryWrapper<MemberGroupUser> wrapper = new QueryWrapper<>();
        wrapper.eq("group_id", groupId);
        Long total = memberGroupUserMapper.selectCount(wrapper);
        return total == null ? 0L : total;
    }

    @Override
    public IPage<MemberGroupUser> pageByGroupId(String groupId, PageVO pageVO) {
        QueryWrapper<MemberGroupUser> wrapper = new QueryWrapper<>();
        wrapper.eq("group_id", groupId);
        return memberGroupUserMapper.selectPage(PageUtil.initPage(pageVO), wrapper);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removeByGroupAndMember(String groupId, String memberId) {
        QueryWrapper<MemberGroupUser> wrapper = new QueryWrapper<>();
        wrapper.eq("group_id", groupId).eq("member_id", memberId);
        return memberGroupUserMapper.delete(wrapper) > 0;
    }

    /**
     * 恢复或新增单条分组-客户关联，避免逻辑删除记录触发唯一键冲突。
     *
     * @param groupId  客户分组 ID
     * @param memberId 客户 ID
     */
    private void upsertRelation(String groupId, String memberId) {
        Map<String, Object> existing = classificationMapper.one(
                "SELECT id FROM li_member_group_user WHERE group_id=? AND member_id=? LIMIT 1",
                groupId, memberId);
        if (existing != null) {
            classificationMapper.update("UPDATE li_member_group_user SET delete_flag=0 WHERE id=?", existing.get("id"));
            return;
        }
        MemberGroupUser relation = new MemberGroupUser();
        relation.setGroupId(groupId);
        relation.setMemberId(memberId);
        memberGroupUserMapper.insert(relation);
    }
}
