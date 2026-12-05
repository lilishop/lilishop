package cn.lili.common.security.context;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.SecurityEnum;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.security.token.SecretKeyUtil;
import cn.lili.common.utils.SpringContextUtil;
import cn.lili.common.utils.JsonUtil;
import io.jsonwebtoken.Jwts;
import jakarta.servlet.http.HttpServletRequest;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.springframework.context.ApplicationContext;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.core.context.SecurityContext;
import org.springframework.security.core.context.SecurityContextHolder;
import org.springframework.web.context.request.RequestContextHolder;
import org.springframework.web.context.request.ServletRequestAttributes;

import java.util.Collections;
import java.util.Date;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 用户上下文单元测试
 *
 * @author Bulbasaur
 * @since 2026-11-11
 */
public class UserContextTest {

    @AfterEach
    public void tearDown() {
        SecurityContextHolder.clearContext();
        RequestContextHolder.resetRequestAttributes();
    }

    /** 必须登录的方法统一返回业务错误，允许匿名的方法继续返回null。 */
    @Test
    void requiredUserRejectsAnonymousButOptionalUserRemainsNullable() {
        Assertions.assertNull(UserContext.getCurrentUser());
        Assertions.assertEquals(ResultCode.USER_NOT_LOGIN,
                Assertions.assertThrows(ServiceException.class, UserContext::requireCurrentUser).getResultCode());
        Assertions.assertEquals(ResultCode.USER_NOT_LOGIN,
                Assertions.assertThrows(ServiceException.class, UserContext::requireCurrentUserId).getResultCode());
        Assertions.assertEquals(ResultCode.USER_NOT_LOGIN,
                Assertions.assertThrows(ServiceException.class, UserContext::requireCurrentStoreId).getResultCode());
    }

    /** 店铺用户校验仅放行STORE角色，未登录或非店铺角色均抛STORE_NOT_LOGIN_ERROR。 */
    @Test
    void requireStoreUserAllowsOnlyStoreRole() {
        Assertions.assertEquals(ResultCode.STORE_NOT_LOGIN_ERROR,
                Assertions.assertThrows(ServiceException.class, UserContext::requireStoreUser).getResultCode());

        AuthUser member = new AuthUser();
        member.setRole(UserEnums.MEMBER);
        var memberAuth = new UsernamePasswordAuthenticationToken("member", null, Collections.emptyList());
        memberAuth.setDetails(member);
        SecurityContextHolder.getContext().setAuthentication(memberAuth);
        Assertions.assertEquals(ResultCode.STORE_NOT_LOGIN_ERROR,
                Assertions.assertThrows(ServiceException.class, UserContext::requireStoreUser).getResultCode());

        AuthUser store = new AuthUser();
        store.setRole(UserEnums.STORE);
        store.setStoreId("store-1");
        var storeAuth = new UsernamePasswordAuthenticationToken("store", null, Collections.emptyList());
        storeAuth.setDetails(store);
        SecurityContextHolder.getContext().setAuthentication(storeAuth);
        Assertions.assertSame(store, UserContext.requireStoreUser());
    }

    /** 店铺ID来自已登录会话，未关联店铺时保持返回null，不额外改变角色校验规则。 */
    @Test
    void requiredStoreIdUsesSessionSnapshotAndAllowsMissingStore() {
        AuthUser user = new AuthUser();
        user.setRole(UserEnums.STORE);
        user.setStoreId("session-store");
        var authentication = new UsernamePasswordAuthenticationToken("user", null, Collections.emptyList());
        authentication.setDetails(user);
        SecurityContextHolder.getContext().setAuthentication(authentication);

        Assertions.assertEquals("session-store", UserContext.requireCurrentStoreId());
        user.setRole(UserEnums.MANAGER);
        Assertions.assertEquals("session-store", UserContext.requireCurrentStoreId());
        user.setStoreId(null);
        Assertions.assertNull(UserContext.requireCurrentStoreId());
    }

    /** 用户和ID均来自会话快照，用户ID方法不会擅自增加会员角色限制。 */
    @Test
    void requiredUserReturnsSessionIdentityForEveryRole() {
        for (UserEnums role : UserEnums.values()) {
            AuthUser user = new AuthUser();
            user.setId("session-" + role.name());
            user.setRole(role);
            var authentication = new UsernamePasswordAuthenticationToken("user", null, Collections.emptyList());
            authentication.setDetails(user);
            SecurityContextHolder.getContext().setAuthentication(authentication);
            Assertions.assertSame(user, UserContext.requireCurrentUser());
            Assertions.assertEquals(user.getId(), UserContext.requireCurrentUserId());
        }
    }

    /**
     * 测试优先从 Spring Security 上下文获取已通过 Filter 校验的用户
     */
    @Test
    @DisplayName("测试从已鉴权的 SecurityContextHolder 获取用户")
    public void testGetCurrentUserFromSecurityContext() {
        AuthUser expectedUser = new AuthUser();
        expectedUser.setUsername("securityUser");
        expectedUser.setId("1001");
        expectedUser.setRole(UserEnums.MEMBER);

        UsernamePasswordAuthenticationToken auth =
                new UsernamePasswordAuthenticationToken("securityUser", null, Collections.emptyList());
        auth.setDetails(expectedUser);

        SecurityContext securityContext = mock(SecurityContext.class);
        when(securityContext.getAuthentication()).thenReturn(auth);
        SecurityContextHolder.setContext(securityContext);

        AuthUser currentUser = UserContext.getCurrentUser();
        Assertions.assertNotNull(currentUser);
        Assertions.assertEquals("securityUser", currentUser.getUsername());
        Assertions.assertEquals("1001", currentUser.getId());
    }

    /**
     * 测试免登录接口场景：已注销或 Redis 无会话的 Token 获取用户返回 null
     */
    @Test
    @DisplayName("测试免登录白名单接口且 Redis 中无会话时返回 null")
    public void testGetCurrentUserWhenTokenRevokedInRedis() {
        AuthUser tokenUser = new AuthUser();
        tokenUser.setUsername("revokedUser");
        tokenUser.setId("2002");
        tokenUser.setRole(UserEnums.MEMBER);

        String validSignedToken = Jwts.builder()
                .claim(SecurityEnum.USER_CONTEXT.getValue(), JsonUtil.toJson(tokenUser))
                .subject("revokedUser")
                .expiration(new Date(System.currentTimeMillis() + 60000))
                .signWith(SecretKeyUtil.generalKey())
                .compact();

        // 模拟 HTTP Request Header
        HttpServletRequest request = mock(HttpServletRequest.class);
        when(request.getHeader(SecurityEnum.HEADER_TOKEN.getValue())).thenReturn(validSignedToken);
        ServletRequestAttributes attributes = new ServletRequestAttributes(request);
        RequestContextHolder.setRequestAttributes(attributes);

        // 模拟 SpringContextUtil 返回 Cache，但 Redis 中已无该 Token（例如已退出登录）
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        Cache cache = mock(Cache.class);
        when(cache.hasKey(anyString())).thenReturn(false);
        when(applicationContext.getBean(Cache.class)).thenReturn(cache);

        try (MockedStatic<SpringContextUtil> springContextUtilMock = Mockito.mockStatic(SpringContextUtil.class)) {
            springContextUtilMock.when(SpringContextUtil::getApplicationContext).thenReturn(applicationContext);
            springContextUtilMock.when(() -> SpringContextUtil.getBean(Cache.class)).thenReturn(cache);

            AuthUser currentUser = UserContext.getCurrentUser();
            // 因为 Redis 中没有会话记录，必须被判定为未登录，返回 null
            Assertions.assertNull(currentUser);
            Assertions.assertEquals(ResultCode.USER_NOT_LOGIN,
                    Assertions.assertThrows(ServiceException.class, UserContext::requireCurrentUserId).getResultCode());
            Assertions.assertEquals(ResultCode.USER_NOT_LOGIN,
                    Assertions.assertThrows(ServiceException.class, UserContext::requireCurrentStoreId).getResultCode());
        }
    }

    /**
     * 测试免登录接口场景：Redis 中会话有效时正常识别用户
     */
    @Test
    @DisplayName("测试免登录白名单接口且 Redis 中会话有效时返回用户")
    public void testGetCurrentUserWhenTokenValidInRedis() {
        AuthUser tokenUser = new AuthUser();
        tokenUser.setUsername("validUser");
        tokenUser.setId("3003");
        tokenUser.setRole(UserEnums.MEMBER);

        String validSignedToken = Jwts.builder()
                .claim(SecurityEnum.USER_CONTEXT.getValue(), JsonUtil.toJson(tokenUser))
                .subject("validUser")
                .expiration(new Date(System.currentTimeMillis() + 60000))
                .signWith(SecretKeyUtil.generalKey())
                .compact();

        HttpServletRequest request = mock(HttpServletRequest.class);
        when(request.getHeader(SecurityEnum.HEADER_TOKEN.getValue())).thenReturn(validSignedToken);
        ServletRequestAttributes attributes = new ServletRequestAttributes(request);
        RequestContextHolder.setRequestAttributes(attributes);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        Cache cache = mock(Cache.class);
        // Redis 中存在该会话记录
        when(cache.hasKey(CachePrefix.ACCESS_TOKEN.getPrefix(UserEnums.MEMBER, "3003") + validSignedToken))
                .thenReturn(true);
        when(applicationContext.getBean(Cache.class)).thenReturn(cache);

        try (MockedStatic<SpringContextUtil> springContextUtilMock = Mockito.mockStatic(SpringContextUtil.class)) {
            springContextUtilMock.when(SpringContextUtil::getApplicationContext).thenReturn(applicationContext);
            springContextUtilMock.when(() -> SpringContextUtil.getBean(Cache.class)).thenReturn(cache);

            AuthUser currentUser = UserContext.getCurrentUser();
            Assertions.assertNotNull(currentUser);
            Assertions.assertEquals("validUser", currentUser.getUsername());
            Assertions.assertEquals("3003", currentUser.getId());
        }
    }

    /**
     * 测试 Fail-Closed：Redis 查询抛异常时拒绝放行令牌，防止已注销令牌在缓存故障期间继续有效
     */
    @Test
    @DisplayName("测试 Redis 查询异常时按 Fail-Closed 返回 null")
    public void testGetCurrentUserFailClosedWhenRedisThrows() {
        AuthUser tokenUser = new AuthUser();
        tokenUser.setUsername("redisDownUser");
        tokenUser.setId("4004");
        tokenUser.setRole(UserEnums.MEMBER);

        String validSignedToken = Jwts.builder()
                .claim(SecurityEnum.USER_CONTEXT.getValue(), JsonUtil.toJson(tokenUser))
                .subject("redisDownUser")
                .expiration(new Date(System.currentTimeMillis() + 60000))
                .signWith(SecretKeyUtil.generalKey())
                .compact();

        HttpServletRequest request = mock(HttpServletRequest.class);
        when(request.getHeader(SecurityEnum.HEADER_TOKEN.getValue())).thenReturn(validSignedToken);
        RequestContextHolder.setRequestAttributes(new ServletRequestAttributes(request));

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        Cache cache = mock(Cache.class);
        when(cache.hasKey(anyString())).thenThrow(new RuntimeException("Redis connection refused"));

        try (MockedStatic<SpringContextUtil> springContextUtilMock = Mockito.mockStatic(SpringContextUtil.class)) {
            springContextUtilMock.when(SpringContextUtil::getApplicationContext).thenReturn(applicationContext);
            springContextUtilMock.when(() -> SpringContextUtil.getBean(Cache.class)).thenReturn(cache);

            Assertions.assertNull(UserContext.getCurrentUser());
        }
    }

    /**
     * 测试兼容 IM 过滤器将 AuthUser 放入 principal 的场景
     */
    @Test
    @DisplayName("测试从 Authentication.principal 读取 AuthUser")
    public void testGetCurrentUserFromPrincipal() {
        AuthUser imUser = new AuthUser();
        imUser.setId("5005");
        imUser.setUsername("imUser");
        imUser.setRole(UserEnums.STORE);

        UsernamePasswordAuthenticationToken auth =
                new UsernamePasswordAuthenticationToken(imUser, null, Collections.emptyList());
        SecurityContextHolder.getContext().setAuthentication(auth);

        AuthUser currentUser = UserContext.getCurrentUser();
        Assertions.assertSame(imUser, currentUser);
    }
}
