package cn.lili.cache.limit.interceptor;

import cn.lili.cache.limit.annotation.LimitPoint;
import cn.lili.cache.limit.enums.LimitTypeEnums;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.UserEnums;
import org.apache.catalina.valves.RemoteIpValve;
import org.aspectj.lang.JoinPoint;
import org.aspectj.lang.reflect.MethodSignature;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.core.context.SecurityContextHolder;
import org.springframework.web.context.request.RequestContextHolder;
import org.springframework.web.context.request.ServletRequestAttributes;

import java.lang.reflect.Method;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * {@link LimitInterceptor} 单元测试，覆盖 IP/USER/SpEL 参数维度、可重复注解叠加、fail-open/fail-closed 降级及只读 SpEL 沙箱。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
class LimitInterceptorTest {

    @AfterEach
    void tearDown() {
        RequestContextHolder.resetRequestAttributes();
        SecurityContextHolder.clearContext();
    }

    /**
     * 验证 IP 限流忽略伪造的 X-Forwarded-For 头，保持 prefix+key+ip 向后兼容格式，且在超限时抛出 LIMIT_ERROR
     */
    @Test
    @DisplayName("IP 维度忽略伪造代理头并在超限时抛出 LIMIT_ERROR")
    void ipLimitUsesRemoteAddrAndRejectsWhenExceeded() throws Exception {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        DefaultRedisScript<Long> script = new DefaultRedisScript<>();
        LimitInterceptor interceptor = new LimitInterceptor(redis, script);

        bindRequest("203.0.113.55", "1.1.1.1");
        Method method = SampleEndpoints.class.getDeclaredMethod("ipLimited");
        JoinPoint jp = mockJoinPoint(new SampleEndpoints(), method, new Object[0]);

        when(redis.execute(eq(script), eq(List.of("pre:login:203.0.113.55")), eq("5"), eq("60")))
                .thenReturn(5L)
                .thenReturn(6L);

        assertDoesNotThrow(() -> interceptor.interceptor(jp));
        ServiceException ex = assertThrows(ServiceException.class, () -> interceptor.interceptor(jp));
        assertEquals(ResultCode.LIMIT_ERROR, ex.getResultCode());
    }

    /**
     * 验证 USER 维度在已登录时使用 :user:{id}，未登录时自动回退为 :ip:{remoteAddr}
     */
    @Test
    @DisplayName("USER 维度区分已登录用户与匿名 IP 回退")
    void userLimitUsesUserIdWhenAuthenticatedAndFallsBackToIp() throws Exception {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        DefaultRedisScript<Long> script = new DefaultRedisScript<>();
        LimitInterceptor interceptor = new LimitInterceptor(redis, script);

        bindRequest("198.51.100.8", null);
        Method method = SampleEndpoints.class.getDeclaredMethod("userLimited");
        JoinPoint jp = mockJoinPoint(new SampleEndpoints(), method, new Object[0]);

        when(redis.execute(eq(script), anyList(), eq("10"), eq("60"))).thenReturn(1L);

        // 未登录：回退到 IP
        assertDoesNotThrow(() -> interceptor.interceptor(jp));
        // 已登录：使用用户 ID
        AuthUser user = AuthUser.builder().id("u-42").username("buyer").role(UserEnums.MEMBER).build();
        SecurityContextHolder.getContext().setAuthentication(
                new UsernamePasswordAuthenticationToken(user, null, Collections.emptyList()));
        assertDoesNotThrow(() -> interceptor.interceptor(jp));

        @SuppressWarnings("unchecked")
        ArgumentCaptor<List<String>> keysCaptor = ArgumentCaptor.forClass(List.class);
        verify(redis, times(2)).execute(eq(script), keysCaptor.capture(), eq("10"), eq("60"));
        assertEquals(List.of("trade:ip:198.51.100.8"), keysCaptor.getAllValues().get(0));
        assertEquals(List.of("trade:user:u-42"), keysCaptor.getAllValues().get(1));
    }

    /**
     * 验证同一方法上重复标注 @LimitPoint 时按声明顺序执行 IP + 手机号双维度校验，任一超限即拒绝
     */
    @Test
    @DisplayName("可重复 @LimitPoint 按顺序校验 IP 与手机号双维度")
    void repeatableLimitPointsEnforceBothIpAndMobile() throws Exception {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        DefaultRedisScript<Long> script = new DefaultRedisScript<>();
        LimitInterceptor interceptor = new LimitInterceptor(redis, script);

        bindRequest("203.0.113.99", null);
        Method method = SampleEndpoints.class.getDeclaredMethod("sendSms", String.class);
        JoinPoint jp = mockJoinPoint(new SampleEndpoints(), method, new Object[]{" 13800138000 "});

        when(redis.execute(eq(script), eq(List.of("sms203.0.113.99")), eq("10"), eq("60"))).thenReturn(1L);
        when(redis.execute(eq(script), eq(List.of("sms_mobile:13800138000")), eq("2"), eq("60"))).thenReturn(3L);

        ServiceException ex = assertThrows(ServiceException.class, () -> interceptor.interceptor(jp));
        assertEquals(ResultCode.LIMIT_ERROR, ex.getResultCode());
        verify(redis).execute(eq(script), eq(List.of("sms203.0.113.99")), eq("10"), eq("60"));
        verify(redis).execute(eq(script), eq(List.of("sms_mobile:13800138000")), eq("2"), eq("60"));
    }

    /**
     * 验证 failOpen=true 在 Redis 抛异常或返回 null 计数时放行，不阻断主流程
     */
    @Test
    @DisplayName("failOpen=true 在 Redis 异常或空计数时放行")
    void failOpenAllowsOnRedisErrorOrNullCount() throws Exception {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        DefaultRedisScript<Long> script = new DefaultRedisScript<>();
        LimitInterceptor interceptor = new LimitInterceptor(redis, script);

        bindRequest("203.0.113.10", null);
        Method method = SampleEndpoints.class.getDeclaredMethod("ipLimited");
        JoinPoint jp = mockJoinPoint(new SampleEndpoints(), method, new Object[0]);

        when(redis.execute(eq(script), anyList(), any(), any())).thenReturn(null);
        assertDoesNotThrow(() -> interceptor.interceptor(jp));

        when(redis.execute(eq(script), anyList(), any(), any())).thenThrow(new RuntimeException("redis down"));
        assertDoesNotThrow(() -> interceptor.interceptor(jp));
    }

    /**
     * 验证 failOpen=false 在 Redis 抛异常或返回 null 计数时拒绝请求，不再静默吞掉 NullPointerException
     */
    @Test
    @DisplayName("failOpen=false 在 Redis 异常或空计数时拒绝请求")
    void failClosedRejectsOnRedisErrorOrNullCount() throws Exception {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        DefaultRedisScript<Long> script = new DefaultRedisScript<>();
        LimitInterceptor interceptor = new LimitInterceptor(redis, script);

        bindRequest("203.0.113.11", null);
        Method method = SampleEndpoints.class.getDeclaredMethod("sendSms", String.class);
        JoinPoint jp = mockJoinPoint(new SampleEndpoints(), method, new Object[]{"13900139000"});

        when(redis.execute(eq(script), anyList(), any(), any())).thenReturn(null);
        ServiceException nullEx = assertThrows(ServiceException.class, () -> interceptor.interceptor(jp));
        assertEquals(ResultCode.LIMIT_ERROR, nullEx.getResultCode());

        when(redis.execute(eq(script), anyList(), any(), any())).thenThrow(new RuntimeException("redis timeout"));
        ServiceException errEx = assertThrows(ServiceException.class, () -> interceptor.interceptor(jp));
        assertEquals(ResultCode.LIMIT_ERROR, errEx.getResultCode());
    }

    /**
     * 验证只读 SimpleEvaluationContext 拒绝危险类型引用表达式，fail-closed 场景下直接拦截
     */
    @Test
    @DisplayName("keyExpression 禁止 T(...) 类型引用")
    void keyExpressionBlocksTypeReference() throws Exception {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        DefaultRedisScript<Long> script = new DefaultRedisScript<>();
        LimitInterceptor interceptor = new LimitInterceptor(redis, script);

        Method method = SampleEndpoints.class.getDeclaredMethod("unsafeExpression");
        JoinPoint jp = mockJoinPoint(new SampleEndpoints(), method, new Object[0]);

        ServiceException ex = assertThrows(ServiceException.class, () -> interceptor.interceptor(jp));
        assertEquals(ResultCode.LIMIT_ERROR, ex.getResultCode());
    }

    /**
     * 验证缺失 RequestContextHolder 时不抛出 NullPointerException，使用 unknown 兜底标识继续执行限流
     */
    @Test
    @DisplayName("无请求上下文时安全使用 unknown 标识")
    void missingRequestAttributesDoesNotThrowNpe() throws Exception {
        StringRedisTemplate redis = mock(StringRedisTemplate.class);
        DefaultRedisScript<Long> script = new DefaultRedisScript<>();
        LimitInterceptor interceptor = new LimitInterceptor(redis, script);

        Method method = SampleEndpoints.class.getDeclaredMethod("ipLimited");
        JoinPoint jp = mockJoinPoint(new SampleEndpoints(), method, new Object[0]);
        when(redis.execute(eq(script), eq(List.of("pre:login:unknown")), eq("5"), eq("60"))).thenReturn(1L);

        assertDoesNotThrow(() -> interceptor.interceptor(jp));
        verify(redis).execute(eq(script), eq(List.of("pre:login:unknown")), eq("5"), eq("60"));
    }

    /**
     * 验证当前 Tomcat 版本的 RemoteIpValve 接受空字符串 trustedProxies（对应 LILI_TRUSTED_PROXIES 默认留空）
     */
    @Test
    @DisplayName("Tomcat RemoteIpValve 支持空 trustedProxies 默认配置")
    void tomcatRemoteIpValveAcceptsEmptyTrustedProxies() {
        RemoteIpValve valve = new RemoteIpValve();
        assertDoesNotThrow(() -> valve.setTrustedProxies(""));
        assertNull(valve.getTrustedProxies());
    }

    /**
     * 绑定模拟 HTTP 请求到当前线程上下文
     *
     * @param remoteAddr 容器解析后的远端 IP
     * @param spoofedXff 可选伪造的 X-Forwarded-For 头
     */
    private void bindRequest(String remoteAddr, String spoofedXff) {
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.setRemoteAddr(remoteAddr);
        if (spoofedXff != null) {
            request.addHeader("X-Forwarded-For", spoofedXff);
        }
        RequestContextHolder.setRequestAttributes(new ServletRequestAttributes(request));
    }

    /**
     * 构造模拟切点
     *
     * @param target 目标实例
     * @param method 目标方法
     * @param args   调用实参
     * @return 模拟 {@link JoinPoint}
     */
    private JoinPoint mockJoinPoint(Object target, Method method, Object[] args) {
        JoinPoint jp = mock(JoinPoint.class);
        MethodSignature signature = mock(MethodSignature.class);
        when(jp.getTarget()).thenReturn(target);
        when(jp.getSignature()).thenReturn(signature);
        when(signature.getMethod()).thenReturn(method);
        when(jp.getArgs()).thenReturn(args);
        return jp;
    }

    /**
     * 测试用假端点类，覆盖单注解、USER 维度、可重复注解及危险表达式场景
     */
    static class SampleEndpoints {

        @LimitPoint(name = "ip_demo", prefix = "pre:", key = "login:", period = 60, limit = 5, limitType = LimitTypeEnums.IP, failOpen = true)
        void ipLimited() {
        }

        @LimitPoint(name = "user_demo", key = "trade", period = 60, limit = 10, limitType = LimitTypeEnums.USER, failOpen = true)
        void userLimited() {
        }

        @LimitPoint(name = "sms_ip", key = "sms", period = 60, limit = 10, limitType = LimitTypeEnums.IP, failOpen = false)
        @LimitPoint(name = "sms_mobile", key = "sms_mobile", keyExpression = "#mobile", period = 60, limit = 2, limitType = LimitTypeEnums.CUSTOMER, failOpen = false)
        void sendSms(String mobile) {
        }

        @LimitPoint(name = "unsafe_expr", key = "unsafe", keyExpression = "T(java.lang.Runtime).getRuntime()", limitType = LimitTypeEnums.CUSTOMER, failOpen = false)
        void unsafeExpression() {
        }
    }
}
