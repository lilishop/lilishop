package cn.lili.security;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.properties.IgnoredUrlsProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.SecurityEnum;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.security.token.SecretKeyUtil;
import cn.lili.modules.member.service.ClerkService;
import cn.lili.modules.member.service.StoreMenuRoleService;
import cn.lili.modules.member.token.StoreTokenGenerate;
import cn.lili.common.utils.JsonUtil;
import io.jsonwebtoken.Jwts;
import jakarta.servlet.FilterChain;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.security.authentication.AuthenticationManager;
import org.springframework.security.core.context.SecurityContextHolder;

import java.util.Date;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 商家端认证过滤器（白名单跳过、无店员记录不抛 NPE、权限不足优雅中止）单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class StoreAuthenticationFilterTest {

    @AfterEach
    void tearDown() {
        SecurityContextHolder.clearContext();
    }

    @Test
    void ignoredUrlWithStaleToken_bypassesAuthenticationFilter() throws Exception {
        IgnoredUrlsProperties ignoredUrls = new IgnoredUrlsProperties();
        ignoredUrls.setUrls(List.of("/store/passport/login/**"));

        StoreAuthenticationFilter filter = new StoreAuthenticationFilter(
                mock(AuthenticationManager.class),
                mock(StoreTokenGenerate.class),
                mock(StoreMenuRoleService.class),
                mock(ClerkService.class),
                mock(Cache.class),
                ignoredUrls
        );

        MockHttpServletRequest request = new MockHttpServletRequest("POST", "/store/passport/login/userLogin");
        request.addHeader(SecurityEnum.HEADER_TOKEN.getValue(), "stale-or-invalid-token");
        MockHttpServletResponse response = new MockHttpServletResponse();
        FilterChain chain = mock(FilterChain.class);

        filter.doFilterInternal(request, response, chain);

        verify(chain).doFilter(request, response);
    }

    @Test
    void nonSuperStoreUserWithoutClerkRecord_returnsNoPermissionWithoutNpe() throws Exception {
        Cache cache = mock(Cache.class);
        ClerkService clerkService = mock(ClerkService.class);
        StoreAuthenticationFilter filter = new StoreAuthenticationFilter(
                mock(AuthenticationManager.class),
                mock(StoreTokenGenerate.class),
                mock(StoreMenuRoleService.class),
                clerkService,
                cache,
                new IgnoredUrlsProperties()
        );

        AuthUser user = new AuthUser();
        user.setId("store-member-1");
        user.setUsername("clerk1");
        user.setRole(UserEnums.STORE);
        user.setIsSuper(false);

        String jwt = Jwts.builder()
                .claim(SecurityEnum.USER_CONTEXT.getValue(), JsonUtil.toJson(user))
                .subject("clerk1")
                .expiration(new Date(System.currentTimeMillis() + 60_000))
                .signWith(SecretKeyUtil.generalKey())
                .compact();

        when(cache.hasKey(CachePrefix.ACCESS_TOKEN.getPrefix(UserEnums.STORE, "store-member-1") + jwt)).thenReturn(true);
        when(cache.get(CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.STORE) + "store-member-1")).thenReturn(null);
        when(clerkService.getClerkByMemberId("store-member-1")).thenReturn(null);

        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/store/order/orders");
        request.addHeader(SecurityEnum.HEADER_TOKEN.getValue(), jwt);
        MockHttpServletResponse response = new MockHttpServletResponse();
        FilterChain chain = mock(FilterChain.class);

        assertDoesNotThrow(() -> filter.doFilterInternal(request, response, chain));
        verify(chain, never()).doFilter(request, response);
        assertEquals(403, response.getStatus());
        assertTrue(response.getContentAsString().contains("权限不足"));
    }

    /** 失效或被注销的令牌访问受保护接口时，返回 HTTP 401 而非 403。 */
    @Test
    void expiredOrInvalidToken_returnsUnauthorized401() throws Exception {
        StoreAuthenticationFilter filter = new StoreAuthenticationFilter(
                mock(AuthenticationManager.class),
                mock(StoreTokenGenerate.class),
                mock(StoreMenuRoleService.class),
                mock(ClerkService.class),
                mock(Cache.class),
                new IgnoredUrlsProperties()
        );

        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/store/order/orders");
        request.addHeader(SecurityEnum.HEADER_TOKEN.getValue(), "invalid.jwt.token");
        MockHttpServletResponse response = new MockHttpServletResponse();
        FilterChain chain = mock(FilterChain.class);

        filter.doFilterInternal(request, response, chain);

        verify(chain, never()).doFilter(request, response);
        assertEquals(401, response.getStatus());
        assertTrue(response.getContentAsString().contains("登录已失效"));
    }
}
