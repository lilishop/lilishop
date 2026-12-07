package cn.lili.modules.system.aspect.interceptor;

import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.permission.entity.vo.SystemLogVO;
import cn.lili.modules.permission.service.SystemLogService;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import org.aspectj.lang.ProceedingJoinPoint;
import org.aspectj.lang.reflect.MethodSignature;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.core.context.SecurityContextHolder;
import org.springframework.web.context.request.RequestContextHolder;
import org.springframework.web.context.request.ServletRequestAttributes;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.Collections;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.after;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.timeout;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * {@link SystemLogAspect} 单元测试，验证去除 {@link ThreadLocal} 后的环绕计时、异常透传、空返回跳过及 SpEL 空值安全。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
class SystemLogAspectTest {

    @AfterEach
    void tearDown() {
        RequestContextHolder.resetRequestAttributes();
        SecurityContextHolder.clearContext();
    }

    /**
     * 回归防线：确保 SystemLogAspect 不再声明 ThreadLocal 字段，避免线程池复用泄漏
     */
    @Test
    @DisplayName("SystemLogAspect 不再持有 ThreadLocal 状态")
    void aspectDeclaresNoThreadLocalFields() {
        for (Field field : SystemLogAspect.class.getDeclaredFields()) {
            assertFalse(ThreadLocal.class.isAssignableFrom(field.getType()),
                    "不应在 SystemLogAspect 中使用 ThreadLocal: " + field.getName());
        }
    }

    /**
     * 验证正常返回非空结果时异步写入日志，包含非负耗时、真实 remoteAddr（忽略伪造 XFF）与 SpEL 内容
     */
    @Test
    @DisplayName("正常返回时异步保存日志且忽略伪造代理头")
    void aroundSavesLogOnNormalReturn() throws Throwable {
        SystemLogService logService = mock(SystemLogService.class);
        SystemLogAspect aspect = new SystemLogAspect(logService);

        MockHttpServletRequest request = new MockHttpServletRequest("POST", "/manager/goods/audit");
        request.setRemoteAddr("198.51.100.20");
        request.addHeader("X-Forwarded-For", "1.2.3.4");
        RequestContextHolder.setRequestAttributes(new ServletRequestAttributes(request));

        AuthUser authUser = AuthUser.builder()
                .id("100")
                .username("admin_demo")
                .role(UserEnums.MANAGER)
                .build();
        UsernamePasswordAuthenticationToken auth =
                new UsernamePasswordAuthenticationToken(authUser, null, Collections.emptyList());
        SecurityContextHolder.getContext().setAuthentication(auth);

        Method method = DemoTarget.class.getDeclaredMethod("updateOrder", String.class);
        ProceedingJoinPoint pjp = mockJoinPoint(method, new Object[]{"ORD-99"}, "ok");

        Object result = aspect.around(pjp);
        assertEquals("ok", result);

        ArgumentCaptor<SystemLogVO> captor = ArgumentCaptor.forClass(SystemLogVO.class);
        verify(logService, timeout(2000)).saveLog(captor.capture());
        SystemLogVO saved = captor.getValue();
        assertEquals("修改订单", saved.getName());
        assertEquals("ORD-99", saved.getCustomerLog());
        assertEquals("198.51.100.20", saved.getIp());
        assertEquals("admin_demo", saved.getUsername());
        assertEquals(-1L, saved.getStoreId());
        assertEquals("/manager/goods/audit", saved.getRequestUrl());
        assertEquals("POST", saved.getRequestType());
        assertTrue(saved.getCostTime() >= 0);
    }

    /**
     * 验证目标方法返回 null 时不写入操作日志
     */
    @Test
    @DisplayName("返回 null 时跳过保存日志")
    void aroundSkipsSaveWhenReturnValueIsNull() throws Throwable {
        SystemLogService logService = mock(SystemLogService.class);
        SystemLogAspect aspect = new SystemLogAspect(logService);

        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/manager/demo");
        RequestContextHolder.setRequestAttributes(new ServletRequestAttributes(request));

        Method method = DemoTarget.class.getDeclaredMethod("updateOrder", String.class);
        ProceedingJoinPoint pjp = mockJoinPoint(method, new Object[]{"ORD-1"}, null);

        assertNull(aspect.around(pjp));
        verify(logService, after(150).never()).saveLog(any());
    }

    /**
     * 验证目标方法抛出异常时原样透传且不保存日志，且同一线程后续正常调用不受影响
     */
    @Test
    @DisplayName("目标方法异常透传且不污染同线程后续调用")
    void aroundPropagatesExceptionWithoutLeakingState() throws Throwable {
        SystemLogService logService = mock(SystemLogService.class);
        SystemLogAspect aspect = new SystemLogAspect(logService);

        MockHttpServletRequest request = new MockHttpServletRequest("POST", "/manager/order/cancel");
        request.setRemoteAddr("127.0.0.1");
        RequestContextHolder.setRequestAttributes(new ServletRequestAttributes(request));

        Method method = DemoTarget.class.getDeclaredMethod("updateOrder", String.class);
        ProceedingJoinPoint failingPjp = mock(ProceedingJoinPoint.class);
        MethodSignature signature = mock(MethodSignature.class);
        when(failingPjp.getSignature()).thenReturn(signature);
        when(signature.getMethod()).thenReturn(method);
        when(failingPjp.proceed()).thenThrow(new IllegalStateException("boom"));

        IllegalStateException ex = assertThrows(IllegalStateException.class, () -> aspect.around(failingPjp));
        assertEquals("boom", ex.getMessage());
        verify(logService, after(150).never()).saveLog(any());

        ProceedingJoinPoint okPjp = mockJoinPoint(method, new Object[]{"ORD-2"}, "done");
        assertEquals("done", aspect.around(okPjp));
        verify(logService, timeout(2000)).saveLog(any(SystemLogVO.class));
    }

    /**
     * 验证 SpEL 表达式求值为 null 或为空字符串时不会触发空指针异常
     */
    @Test
    @DisplayName("SpEL 表达式为空或求值为 null 时安全保存日志")
    void aroundHandlesNullSpelResultSafely() throws Throwable {
        SystemLogService logService = mock(SystemLogService.class);
        SystemLogAspect aspect = new SystemLogAspect(logService);

        MockHttpServletRequest request = new MockHttpServletRequest("POST", "/manager/null-spel");
        request.setRemoteAddr("::1");
        RequestContextHolder.setRequestAttributes(new ServletRequestAttributes(request));

        Method method = DemoTarget.class.getDeclaredMethod("updateOrder", String.class);
        ProceedingJoinPoint pjp = mockJoinPoint(method, new Object[]{null}, "ok");

        assertEquals("ok", aspect.around(pjp));
        ArgumentCaptor<SystemLogVO> captor = ArgumentCaptor.forClass(SystemLogVO.class);
        verify(logService, timeout(2000)).saveLog(captor.capture());
        assertEquals("", captor.getValue().getCustomerLog());
        assertEquals("127.0.0.1", captor.getValue().getIp());
        assertEquals("游客", captor.getValue().getUsername());
        assertEquals(-2L, captor.getValue().getStoreId());
    }

    /**
     * 构造带目标方法签名与返回值的模拟环绕切点
     *
     * @param method 目标方法
     * @param args   调用实参
     * @param rvt    目标方法返回值
     * @return 模拟的 {@link ProceedingJoinPoint}
     * @throws Throwable Mockito stubbing 声明异常
     */
    private ProceedingJoinPoint mockJoinPoint(Method method, Object[] args, Object rvt) throws Throwable {
        ProceedingJoinPoint pjp = mock(ProceedingJoinPoint.class);
        MethodSignature signature = mock(MethodSignature.class);
        when(pjp.getSignature()).thenReturn(signature);
        when(signature.getMethod()).thenReturn(method);
        when(pjp.getArgs()).thenReturn(args);
        when(pjp.proceed()).thenReturn(rvt);
        return pjp;
    }

    /**
     * 测试用假目标类，提供标注了 {@link SystemLogPoint} 的方法签名
     */
    static class DemoTarget {
        @SystemLogPoint(description = "修改订单", customerLog = "#orderSn")
        String updateOrder(String orderSn) {
            return orderSn;
        }
    }
}
