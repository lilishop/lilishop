package cn.lili.modules.member.classification;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.vo.MemberSearchVO;
import cn.lili.modules.member.entity.vo.MemberVO;
import cn.lili.modules.member.mapper.MemberMapper;
import cn.lili.modules.member.support.MemberManageSupport;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * 原客户列表与统一圈选基础查询的同源计数、关联字段及空名单回归测试，不连接数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
class ClassificationMemberQueryTest {

    /** 空 ID 查询必须在访问 Mapper 之前返回空集合。 */
    @Test
    void emptyIdsNeverQueryAllMembers() {
        MemberMapper mapper = mock(MemberMapper.class);
        MemberManageSupport support = new MemberManageSupport(null, null);
        assertEquals(List.of(), support.listFieldsByMemberIds(mapper, "id", List.of()));
        verifyNoInteractions(mapper);
    }

    /** 组关系通过会员 ID 关联，列表与计数的昵称、等级、分组条件完全一致。 */
    @Test
    void listAndCountUseSameFilters() {
        MemberMapper mapper = mock(MemberMapper.class);
        MemberManageSupport support = new MemberManageSupport(null, null);
        MemberSearchVO query = new MemberSearchVO();
        query.setGroupId("group-1");
        query.setGradeId("gold");
        query.setNickName("采购");

        when(mapper.pageByMemberVO(any(), any())).thenReturn(new Page<MemberVO>());
        support.getMemberPage(mapper, query, new PageVO());
        support.getMemberNum(mapper, query);

        ArgumentCaptor<Wrapper> listCaptor = ArgumentCaptor.forClass(Wrapper.class);
        ArgumentCaptor<Wrapper> countCaptor = ArgumentCaptor.forClass(Wrapper.class);
        verify(mapper).pageByMemberVO(any(), listCaptor.capture());
        verify(mapper).countMatching(countCaptor.capture());

        String listSql = listCaptor.getValue().getCustomSqlSegment();
        String countSql = countCaptor.getValue().getCustomSqlSegment();
        assertTrue(listSql.contains("gu.member_id=m.id"));
        assertTrue(countSql.contains("gu.member_id=m.id"));
        assertTrue(countSql.contains("m.nick_name"));
        assertTrue(countSql.contains("m.grade_id"));
        assertEquals(listSql.replace(" ORDER BY m.create_time DESC", ""), countSql);
    }
}
