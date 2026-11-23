package cn.lili.controller.goods;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.goods.service.GoodsArrivalNoticeService;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.core.context.SecurityContextHolder;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.Collections;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.*;

/**
 * 到货提醒控制器登录与数据归属回归，使用真实用户上下文阻止匿名调用触达业务层。
 * @author Bulbasaur
 * @since 2026-11-23
 */
class GoodsArrivalBuyerControllerTest {
    /** 清理线程会话，避免测试账号互相污染。 */
    @AfterEach
    void clearSession() {
        SecurityContextHolder.clearContext();
    }

    /** 查询、登记、取消均必须在调用业务服务前拒绝匿名请求。 */
    @Test
    void anonymousRequestsNeverReachService() {
        var service = mock(GoodsArrivalNoticeService.class);
        var controller = new GoodsArrivalBuyerController();
        ReflectionTestUtils.setField(controller, "service", service);
        assertEquals(ResultCode.USER_NOT_LOGIN, assertThrows(ServiceException.class,
                () -> controller.state("sku")).getResultCode());
        assertEquals(ResultCode.USER_NOT_LOGIN, assertThrows(ServiceException.class,
                () -> controller.register("sku")).getResultCode());
        assertEquals(ResultCode.USER_NOT_LOGIN, assertThrows(ServiceException.class,
                () -> controller.cancel("sku")).getResultCode());
        verifyNoInteractions(service);
    }

    /** 三个入口统一使用服务端会话会员ID，规格参数仅用于定位商品。 */
    @Test
    void allActionsUseCurrentSessionMemberId() {
        AuthUser user = new AuthUser();
        user.setId("session-member");
        user.setRole(UserEnums.MEMBER);
        var authentication = new UsernamePasswordAuthenticationToken("member", null, Collections.emptyList());
        authentication.setDetails(user);
        SecurityContextHolder.getContext().setAuthentication(authentication);
        var service = mock(GoodsArrivalNoticeService.class);
        var controller = new GoodsArrivalBuyerController();
        ReflectionTestUtils.setField(controller, "service", service);
        controller.state("sku");
        controller.register("sku");
        controller.cancel("sku");
        verify(service).state("session-member", "sku");
        verify(service).register("session-member", "sku");
        verify(service).cancel("session-member", "sku");
    }
}
