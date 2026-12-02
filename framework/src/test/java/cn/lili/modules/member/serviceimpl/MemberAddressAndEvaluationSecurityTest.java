package cn.lili.modules.member.serviceimpl;

import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.member.entity.dos.MemberAddress;
import cn.lili.modules.member.entity.dos.MemberEvaluation;
import cn.lili.modules.member.mapper.MemberAddressMapper;
import cn.lili.modules.member.mapper.MemberEvaluationMapper;
import cn.lili.modules.member.service.MemberExperienceService;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 客户收货地址与商品评价安全归属及边界回归测试。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
class MemberAddressAndEvaluationSecurityTest {

    /**
     * 初始化 MyBatis-Plus 实体元数据缓存，支持无容器单测中构造 LambdaUpdateWrapper。
     */
    @BeforeAll
    static void initTableInfo() {
        MapperBuilderAssistant assistant = new MapperBuilderAssistant(new MybatisConfiguration(), "");
        TableInfoHelper.initTableInfo(assistant, MemberAddress.class);
        TableInfoHelper.initTableInfo(assistant, MemberEvaluation.class);
    }

    /**
     * 验证买家修改地址时不能通过伪造入参 memberId 篡改他人地址或清空他人默认地址。
     */
    @Test
    void updateMemberAddressLocksOriginalMemberIdAndRejectsMissing() {
        MemberAddressMapper mapper = mock(MemberAddressMapper.class);
        MemberAddressServiceImpl service = new MemberAddressServiceImpl(mapper, mock(MemberExperienceService.class));

        MemberAddress original = new MemberAddress();
        original.setId("addr-1");
        original.setMemberId("member-1");
        when(mapper.selectOne(any())).thenReturn(original);
        when(mapper.updateById(any(MemberAddress.class))).thenReturn(1);

        AuthUser buyer = AuthUser.builder().id("member-1").role(UserEnums.MEMBER).isSuper(null).build();
        try (MockedStatic<UserContext> ctx = mockStatic(UserContext.class)) {
            ctx.when(UserContext::getCurrentUser).thenReturn(buyer);

            MemberAddress forged = new MemberAddress();
            forged.setId("addr-1");
            forged.setMemberId("victim-2");
            forged.setIsDefault(true);

            MemberAddress updated = service.updateMemberAddress(forged);
            assertThat(updated.getMemberId()).isEqualTo("member-1");
            verify(mapper).updateById(forged);

            when(mapper.selectOne(any())).thenReturn(null);
            assertThrows(ServiceException.class, () -> service.updateMemberAddress(forged));
        }
    }

    /**
     * 验证默认地址查询兼容多条异常记录，不抛 TooManyResultsException。
     */
    @Test
    void getDefaultMemberAddressReturnsFirstSafely() {
        MemberAddressMapper mapper = mock(MemberAddressMapper.class);
        MemberAddressServiceImpl service = new MemberAddressServiceImpl(mapper, mock(MemberExperienceService.class));

        MemberAddress latest = new MemberAddress();
        latest.setId("addr-latest");
        when(mapper.selectList(any())).thenReturn(List.of(latest));

        AuthUser buyer = AuthUser.builder().id("member-1").role(UserEnums.MEMBER).build();
        try (MockedStatic<UserContext> ctx = mockStatic(UserContext.class)) {
            ctx.when(UserContext::getCurrentUser).thenReturn(buyer);
            assertThat(service.getDefaultMemberAddress()).isSameAs(latest);
        }
    }

    /**
     * 验证平台管理员调用待回复评价数时不触发 requireCurrentStoreId 异常，且空主键查询安全返回 null。
     */
    @Test
    void managerWaitReplyNumDoesNotRequireStoreIdAndNullQueryIsSafe() {
        MemberEvaluationMapper mapper = mock(MemberEvaluationMapper.class);
        MemberEvaluationServiceImpl service = new MemberEvaluationServiceImpl(mapper, null, null, null, null, null, null);
        when(mapper.selectCount(any())).thenReturn(5L);
        when(mapper.selectById("missing")).thenReturn(null);

        AuthUser manager = AuthUser.builder().id("admin-1").role(UserEnums.MANAGER).build();
        try (MockedStatic<UserContext> ctx = mockStatic(UserContext.class)) {
            ctx.when(UserContext::getCurrentUser).thenReturn(manager);
            ctx.when(UserContext::requireCurrentStoreId).thenThrow(new AssertionError("平台管理员不应调用 requireCurrentStoreId"));

            assertThat(service.getWaitReplyNum()).isEqualTo(5L);
            assertThat(service.queryById("missing")).isNull();
        }
    }

    /**
     * 验证店铺名称同步通过显式 updateStoreName 生效且空 storeId 直接短路。
     */
    @Test
    void evaluationUpdateStoreNameGuardsBlankStoreId() {
        MemberEvaluationMapper mapper = mock(MemberEvaluationMapper.class);
        MemberEvaluationServiceImpl service = new MemberEvaluationServiceImpl(mapper, null, null, null, null, null, null);
        when(mapper.update(isNull(), any(Wrapper.class))).thenReturn(2);

        assertThat(service.updateStoreName(" ", "新店名")).isFalse();
        assertThat(service.updateStoreName("store-1", "新店名")).isTrue();
    }
}
