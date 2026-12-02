package cn.lili.modules.distribution.serviceimpl;

import cn.lili.modules.distribution.entity.dos.Distribution;
import cn.lili.modules.distribution.entity.dto.DistributionMemberUpdateDTO;
import cn.lili.modules.distribution.mapper.DistributionCustomerRelationMapper;
import cn.lili.modules.distribution.mapper.DistributionMapper;
import cn.lili.modules.distribution.service.DistributionCustomerRelationService;
import cn.lili.modules.distribution.service.DistributionGradeService;
import cn.lili.modules.distribution.service.DistributionRecruitService;
import cn.lili.modules.distribution.support.DistributionMemberAdminSupport;
import cn.lili.modules.distribution.support.DistributionMemberExportSupport;
import cn.lili.modules.distribution.support.DistributionMemberSupport;
import cn.lili.modules.distribution.support.DistributionParentBindSupport;
import cn.lili.modules.distribution.support.DistributionPromotionSupport;
import cn.lili.modules.distribution.support.DistributionSettingSupport;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.service.MemberService;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 管理端清除/改绑上级：Wrapper 写 null，并兜底同步内存对象。
 *
 * @author Mike
 * @date 2026-09-10
 */
class DistributionServiceImplUpdateParentByAdminTest {

    private DistributionServiceImpl service;
    private DistributionMapper distributionMapper;
    private DistributionParentBindSupport parentBindSupport;
    private MemberService memberService;
    private DistributionCustomerRelationService customerRelationService;
    private DistributionGradeService gradeService;

    /**
     * 初始化分销实体的MyBatis-Plus元数据。
     */
    @BeforeAll
    static void initDistributionEntityCache() {
        TableInfoHelper.initTableInfo(
                new MapperBuilderAssistant(new MybatisConfiguration(), ""),
                Distribution.class);
    }

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        distributionMapper = mock(DistributionMapper.class);
        parentBindSupport = mock(DistributionParentBindSupport.class);
        memberService = mock(MemberService.class);
        customerRelationService = mock(DistributionCustomerRelationService.class);
        gradeService = mock(DistributionGradeService.class);
        DistributionRecruitService recruitService = mock(DistributionRecruitService.class);
        DistributionMemberSupport memberSupport = mock(DistributionMemberSupport.class);
        DistributionMemberAdminSupport adminSupport = new DistributionMemberAdminSupport(
                memberService, gradeService, recruitService, customerRelationService,
                mock(DistributionCustomerRelationMapper.class), memberSupport);
        service = new DistributionServiceImpl(
                distributionMapper,
                memberService,
                customerRelationService,
                recruitService,
                gradeService,
                memberSupport,
                mock(DistributionSettingSupport.class),
                parentBindSupport,
                adminSupport,
                mock(DistributionMemberExportSupport.class),
                mock(DistributionPromotionSupport.class));
        doNothing().when(parentBindSupport).syncInviteCountAndGrade(anyString());
    }

    /**
     * 验证管理员解除已有上级时通过更新条件清空上级字段。
     */
    @Test
    void updateParentByAdmin_clearsParentWithWrapperWhenOldParentExists() {
        Distribution child = child("D1", "P1");
        when(distributionMapper.selectById("D1")).thenReturn(child);
        when(distributionMapper.update(isNull(), any(LambdaUpdateWrapper.class))).thenReturn(1);

        service.updateParentByAdmin("D1", null);

        ArgumentCaptor<LambdaUpdateWrapper<Distribution>> captor =
                ArgumentCaptor.forClass(LambdaUpdateWrapper.class);
        verify(distributionMapper).update(isNull(), captor.capture());
        assertThat(captor.getValue().getSqlSet()).contains("parent_distribution_id");
        verify(parentBindSupport).syncInviteCountAndGrade("P1");
        verify(distributionMapper, never()).updateById(any(Distribution.class));
    }

    /**
     * 验证分销员已无上级时不重复更新。
     */
    @Test
    void updateParentByAdmin_skipsUpdateWhenAlreadyNoParent() {
        Distribution child = child("D1", null);
        when(distributionMapper.selectById("D1")).thenReturn(child);

        service.updateParentByAdmin("D1", null);

        verify(distributionMapper, never()).update(isNull(), any(LambdaUpdateWrapper.class));
        verify(distributionMapper, never()).updateById(any(Distribution.class));
        verify(parentBindSupport, never()).syncInviteCountAndGrade(anyString());
    }

    /**
     * 验证管理员重新绑定上级时按ID更新分销记录。
     */
    @Test
    void updateParentByAdmin_rebindsParentByUpdateById() {
        Distribution child = child("D1", "P1");
        when(distributionMapper.selectById("D1")).thenReturn(child);
        when(distributionMapper.updateById(any(Distribution.class))).thenReturn(1);

        service.updateParentByAdmin("D1", "P2");

        ArgumentCaptor<Distribution> captor = ArgumentCaptor.forClass(Distribution.class);
        verify(distributionMapper).updateById(captor.capture());
        assertThat(captor.getValue().getParentDistributionId()).isEqualTo("P2");
        verify(distributionMapper, never()).update(isNull(), any(LambdaUpdateWrapper.class));
        verify(parentBindSupport).syncInviteCountAndGrade("P1");
        verify(parentBindSupport).syncInviteCountAndGrade("P2");
    }

    /**
     * 验证修改会员时先清空实体上级字段再执行最终更新。
     */
    @Test
    void updateMember_clearsParentOnEntityBeforeFinalUpdateById() {
        Distribution child = child("D1", "P1");
        child.setMemberId("M1");
        when(distributionMapper.selectById("D1")).thenReturn(child);
        when(distributionMapper.update(isNull(), any(LambdaUpdateWrapper.class))).thenReturn(1);
        when(distributionMapper.updateById(any(Distribution.class))).thenReturn(1);

        Member member = new Member();
        member.setId("M1");
        member.setNickName("原昵称");
        when(memberService.getById("M1")).thenReturn(member);
        when(customerRelationService.getActiveRelation("M1")).thenReturn(null);

        DistributionMemberUpdateDTO updateDTO = new DistributionMemberUpdateDTO();
        updateDTO.setNickname("新昵称");
        updateDTO.setInviterMobile("");

        service.updateMember("D1", updateDTO);

        ArgumentCaptor<Distribution> captor = ArgumentCaptor.forClass(Distribution.class);
        verify(distributionMapper).updateById(captor.capture());
        assertThat(captor.getValue().getParentDistributionId()).isNull();
    }

    /**
     * 构造下级分销员测试数据。
     *
     * @param id       测试数据ID
     * @param parentId 上级ID
     * @return 下级分销员测试数据
     */
    private static Distribution child(String id, String parentId) {
        Distribution distribution = new Distribution();
        distribution.setId(id);
        distribution.setParentDistributionId(parentId);
        return distribution;
    }
}
