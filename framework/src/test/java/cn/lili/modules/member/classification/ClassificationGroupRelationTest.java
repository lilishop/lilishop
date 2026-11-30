package cn.lili.modules.member.classification;

import cn.lili.modules.member.entity.dos.MemberGroupUser;
import cn.lili.modules.member.mapper.MemberClassificationMapper;
import cn.lili.modules.member.serviceimpl.MemberGroupUserServiceImpl;
import org.junit.jupiter.api.Test;
import org.mockito.Answers;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.startsWith;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 原人工分组多组关联、重复添加和历史关系恢复测试，不使用数据源。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
class ClassificationGroupRelationTest {

    /** 相同客户加入第二个分组时，只在目标组查重，不能被其他组阻止。 */
    @Test
    void memberCanJoinAnotherGroup() {
        MemberClassificationMapper db = mock(MemberClassificationMapper.class, invocation ->
                "one".equals(invocation.getMethod().getName()) ? null : Answers.RETURNS_DEFAULTS.answer(invocation));
        when(db.one(startsWith("SELECT id FROM li_member_group WHERE"), eq("group-2")))
                .thenReturn(Map.of("id", "group-2"));
        when(db.count(startsWith("SELECT COUNT(*) FROM li_member WHERE"), eq("member-1")))
                .thenReturn(1L);

        MemberGroupUserServiceImpl service = spy(new MemberGroupUserServiceImpl());
        ReflectionTestUtils.setField(service, "classificationMapper", db);
        doReturn(true).when(service).save(any(MemberGroupUser.class));

        assertTrue(service.updateGroupUsers("group-2", List.of("member-1", "member-1")));
        verify(db).one(contains("group_id=? AND member_id=?"), eq("group-2"), eq("member-1"));
        verify(service, times(1)).save(argThat(rel ->
                "group-2".equals(rel.getGroupId()) && "member-1".equals(rel.getMemberId())));
    }

    /** 移除后重新加入必须复用历史关系，避免逻辑删除位导致唯一键冲突。 */
    @Test
    void deletedRelationIsRestored() {
        MemberClassificationMapper db = mock(MemberClassificationMapper.class);
        when(db.one(startsWith("SELECT id FROM li_member_group WHERE"), eq("group-1")))
                .thenReturn(Map.of("id", "group-1"));
        when(db.count(startsWith("SELECT COUNT(*) FROM li_member WHERE"), eq("member-1")))
                .thenReturn(1L);
        when(db.one(contains("group_id=? AND member_id=?"), eq("group-1"), eq("member-1")))
                .thenReturn(Map.of("id", "old-relation"));

        MemberGroupUserServiceImpl service = spy(new MemberGroupUserServiceImpl());
        ReflectionTestUtils.setField(service, "classificationMapper", db);

        assertTrue(service.updateGroupUsers("group-1", List.of("member-1")));
        verify(service, never()).save(any(MemberGroupUser.class));
        verify(db).update(contains("SET delete_flag=0"), eq("old-relation"));
    }
}
