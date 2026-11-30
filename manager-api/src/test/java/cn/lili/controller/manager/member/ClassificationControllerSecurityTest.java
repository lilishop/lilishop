package cn.lili.controller.manager.member;

import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.member.classification.ClassificationAudienceService;
import cn.lili.modules.member.classification.ClassificationMetricService;
import cn.lili.modules.member.classification.ClassificationModels.Action;
import cn.lili.modules.member.classification.ClassificationModels.Operation;
import cn.lili.modules.member.classification.ClassificationOperationService;
import cn.lili.modules.member.classification.ClassificationTaxonomyService;
import cn.lili.timetask.handler.impl.member.MemberClassificationExecute;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * 分类维护与发券权限入口边界测试，角色上下文及服务全部模拟，不启动应用或数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
class ClassificationControllerSecurityTest {

    private final ClassificationOperationService operations = mock(ClassificationOperationService.class);

    /** 构建无容器控制器。 */
    private MemberClassificationController controller() {
        return new MemberClassificationController(
                mock(ClassificationTaxonomyService.class),
                mock(ClassificationAudienceService.class),
                operations,
                mock(ClassificationMetricService.class),
                mock(MemberClassificationExecute.class));
    }

    /** 普通分类维护路径不得代为发券。 */
    @Test
    void maintainEndpointCannotGrantCoupon() {
        try (MockedStatic<UserContext> context = mockStatic(UserContext.class)) {
            AuthUser user = mock(AuthUser.class);
            when(user.getId()).thenReturn("manager");
            when(user.getRole()).thenReturn(UserEnums.MANAGER);
            context.when(UserContext::requireCurrentUser).thenReturn(user);

            Operation dto = new Operation("snapshot", Action.COUPON, List.of("coupon"), "request");
            assertThrows(ServiceException.class, () -> controller().createTask(dto));
            verifyNoInteractions(operations);
        }
    }

    /** 发券路径只接受发券操作，避免用发券权限修改客户分类。 */
    @Test
    void grantEndpointCannotMaintainGroups() {
        try (MockedStatic<UserContext> context = mockStatic(UserContext.class)) {
            AuthUser user = mock(AuthUser.class);
            when(user.getRole()).thenReturn(UserEnums.MANAGER);
            context.when(UserContext::requireCurrentUser).thenReturn(user);

            Operation dto = new Operation("snapshot", Action.GROUP_ADD, List.of("group"), "request");
            assertThrows(ServiceException.class, () -> controller().grant(dto));
            verifyNoInteractions(operations);
        }
    }

    /** 商家会话即使错误到达控制器也不能获取平台客户名单。 */
    @Test
    void storeRoleCannotReadPlatformAudience() {
        try (MockedStatic<UserContext> context = mockStatic(UserContext.class)) {
            AuthUser user = mock(AuthUser.class);
            when(user.getRole()).thenReturn(UserEnums.STORE);
            context.when(UserContext::requireCurrentUser).thenReturn(user);

            assertThrows(ServiceException.class, () -> controller().options());
        }
    }
}
