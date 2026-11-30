package cn.lili.modules.member.serviceimpl;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.MemberGroupUser;
import cn.lili.modules.member.mapper.MemberClassificationMapper;
import cn.lili.modules.member.mapper.MemberGroupUserMapper;
import cn.lili.modules.member.service.MemberGroupUserService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.service.impl.ServiceImpl;
import org.springframework.beans.factory.annotation.Autowired;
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
public class MemberGroupUserServiceImpl extends ServiceImpl<MemberGroupUserMapper, MemberGroupUser> implements MemberGroupUserService {

    @Autowired
    private MemberClassificationMapper classificationMapper;

    /**
     * 将客户批量加入指定分组，不覆盖其他分组；通过分组行锁串行化同组写入并防止重复关联。
     *
     * @param groupId   客户分组 ID
     * @param memberIds 待加入客户 ID 列表
     * @return 是否成功
     */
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
            Map<String, Object> existing = classificationMapper.one(
                    "SELECT id FROM li_member_group_user WHERE group_id=? AND member_id=? LIMIT 1",
                    groupId, memberId);
            if (existing != null) {
                classificationMapper.update("UPDATE li_member_group_user SET delete_flag=0 WHERE id=?", existing.get("id"));
                continue;
            }
            MemberGroupUser relation = new MemberGroupUser();
            relation.setGroupId(groupId);
            relation.setMemberId(memberId);
            this.save(relation);
        }
        return true;
    }

    /**
     * 兼容原覆盖式设置入口；先按序锁定并验证全部目标分组，失败时回滚保留原关系。
     *
     * @param memberId 客户 ID
     * @param groupIds 目标分组 ID 列表
     * @return 是否成功
     */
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
        this.remove(new QueryWrapper<MemberGroupUser>().eq("member_id", memberId));
        for (String groupId : targets) {
            updateGroupUsers(groupId, List.of(memberId));
        }
        return true;
    }

    /**
     * 统计指定分组下的有效人工关联数量。
     *
     * @param groupId 客户分组 ID
     * @return 组内有效客户数
     */
    @Override
    public long countByGroupId(String groupId) {
        QueryWrapper<MemberGroupUser> wrapper = new QueryWrapper<>();
        wrapper.eq("group_id", groupId);
        return this.count(wrapper);
    }

    /**
     * 分页查看指定分组下的有效客户关联。
     *
     * @param groupId 客户分组 ID
     * @param pageVO  分页参数
     * @return 关联分页结果
     */
    @Override
    public IPage<MemberGroupUser> pageByGroupId(String groupId, PageVO pageVO) {
        QueryWrapper<MemberGroupUser> wrapper = new QueryWrapper<>();
        wrapper.eq("group_id", groupId);
        return this.page(PageUtil.initPage(pageVO), wrapper);
    }

    /**
     * 仅逻辑移除指定分组与客户的关联，保留其他分组及历史关联行。
     *
     * @param groupId  客户分组 ID
     * @param memberId 客户 ID
     * @return 是否成功
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removeByGroupAndMember(String groupId, String memberId) {
        QueryWrapper<MemberGroupUser> wrapper = new QueryWrapper<>();
        wrapper.eq("group_id", groupId).eq("member_id", memberId);
        return this.remove(wrapper);
    }
}
