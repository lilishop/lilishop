package cn.lili.security;

import cn.hutool.core.util.StrUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.properties.IgnoredUrlsProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.PermissionEnum;
import cn.lili.common.security.enums.SecurityEnum;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.security.token.SecretKeyUtil;
import cn.lili.common.utils.ResponseUtil;
import cn.lili.modules.member.entity.dos.Clerk;
import cn.lili.modules.member.service.ClerkService;
import cn.lili.modules.member.service.StoreMenuRoleService;
import cn.lili.modules.member.token.StoreTokenGenerate;
import cn.lili.common.utils.JsonUtil;
import io.jsonwebtoken.Claims;
import io.jsonwebtoken.ExpiredJwtException;
import io.jsonwebtoken.JwtException;
import io.jsonwebtoken.Jwts;
import jakarta.servlet.FilterChain;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import lombok.extern.slf4j.Slf4j;
import org.springframework.security.authentication.AuthenticationManager;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.core.GrantedAuthority;
import org.springframework.security.core.authority.SimpleGrantedAuthority;
import org.springframework.security.core.context.SecurityContextHolder;
import org.springframework.security.web.authentication.www.BasicAuthenticationFilter;
import org.springframework.util.PatternMatchUtils;
import org.springframework.web.bind.annotation.RequestMethod;

import javax.naming.NoPermissionException;
import java.io.IOException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;

/**
 * 商家端请求认证与菜单权限过滤器。
 * <p>执行顺序与状态码约定：
 * <ol>
 *     <li>命中免鉴权白名单（{@link IgnoredUrlsProperties}）时直接放行，避免携带失效令牌访问登录/刷新接口被误拦；</li>
 *     <li>未携带 {@code accessToken} 时交由后续 Spring Security 授权链判定（受保护接口由入口点返回 HTTP 401）；</li>
 *     <li>校验 JWT 签名、有效期、载荷完整性及 Redis 商家会话存活态，无效或已注销时直接写出 HTTP 401；</li>
 *     <li>非超级管理员按店员菜单权限集合校验接口访问权（GET 校验 {@code SUPER/QUERY}，写操作仅校验 {@code SUPER}），
 *         缺失店员记录或无权访问时按 Fail-Closed 策略写出 HTTP 403。</li>
 * </ol>
 *
 * @author Chopper
 */
@Slf4j
public class StoreAuthenticationFilter extends BasicAuthenticationFilter {

    /** 缓存服务，用于校验商家令牌存活态及读写店员菜单权限缓存 */
    private final Cache cache;

    /** 商家端令牌生成与菜单权限集合组装器 */
    private final StoreTokenGenerate storeTokenGenerate;

    /** 店铺菜单角色服务 */
    private final StoreMenuRoleService storeMenuRoleService;

    /** 店员服务，用于根据会员 ID 查询店员归属与角色 */
    private final ClerkService clerkService;

    /** 免鉴权路径白名单配置 */
    private final IgnoredUrlsProperties ignoredUrlsProperties;

    /**
     * 兼容构造器（不配置免鉴权白名单，所有带令牌请求均进入认证流程）。
     *
     * @param authenticationManager 认证管理器
     * @param storeTokenGenerate    商家端令牌与权限组装器
     * @param storeMenuRoleService  店铺菜单角色服务
     * @param clerkService          店员服务
     * @param cache                 缓存服务
     */
    public StoreAuthenticationFilter(AuthenticationManager authenticationManager,
                                     StoreTokenGenerate storeTokenGenerate,
                                     StoreMenuRoleService storeMenuRoleService,
                                     ClerkService clerkService,
                                     Cache cache) {
        this(authenticationManager, storeTokenGenerate, storeMenuRoleService, clerkService, cache, null);
    }

    /**
     * 构造商家端认证与权限过滤器。
     *
     * @param authenticationManager 认证管理器
     * @param storeTokenGenerate    商家端令牌与权限组装器
     * @param storeMenuRoleService  店铺菜单角色服务
     * @param clerkService          店员服务
     * @param cache                 缓存服务
     * @param ignoredUrlsProperties 免鉴权路径白名单配置，可为空
     */
    public StoreAuthenticationFilter(AuthenticationManager authenticationManager,
                                     StoreTokenGenerate storeTokenGenerate,
                                     StoreMenuRoleService storeMenuRoleService,
                                     ClerkService clerkService,
                                     Cache cache,
                                     IgnoredUrlsProperties ignoredUrlsProperties) {
        super(authenticationManager);
        this.storeTokenGenerate = storeTokenGenerate;
        this.storeMenuRoleService = storeMenuRoleService;
        this.clerkService = clerkService;
        this.cache = cache;
        this.ignoredUrlsProperties = ignoredUrlsProperties;
    }

    /**
     * 拦截 {@code /store/**} 请求，完成白名单跳过、JWT 会话校验及店员菜单权限过滤。
     *
     * @param request  HTTP 请求
     * @param response HTTP 响应
     * @param chain    过滤器链
     * @throws IOException      写出响应或放行发生 I/O 异常时抛出
     * @throws ServletException 过滤器链处理异常时抛出
     */
    @Override
    protected void doFilterInternal(HttpServletRequest request, HttpServletResponse response, FilterChain chain)
            throws IOException, ServletException {
        // 忽略无需鉴权的路径，避免携带旧令牌访问登录/公开接口时被误拦为 401
        if (isIgnoredUrl(request.getRequestURI())) {
            chain.doFilter(request, response);
            return;
        }

        // 从 header 中获取 jwt
        String jwt = request.getHeader(SecurityEnum.HEADER_TOKEN.getValue());
        // 如果没有 token 则放行交由后续授权规则判定
        if (StrUtil.isBlank(jwt)) {
            chain.doFilter(request, response);
            return;
        }

        // 获取用户信息，存入 context
        UsernamePasswordAuthenticationToken authentication = getAuthentication(jwt, response);
        if (authentication != null) {
            try {
                customAuthentication(request, response, authentication);
                SecurityContextHolder.getContext().setAuthentication(authentication);
            } catch (NoPermissionException e) {
                return;
            }
            chain.doFilter(request, response);
        }
    }

    /**
     * 使用通配符规则判断请求路径是否命中已授权路径集合。
     *
     * @param permissions 已授权路径模式集合
     * @param url         当前请求路径
     * @return 命中返回 {@code true}，集合为空或未命中返回 {@code false}
     */
    boolean match(List<String> permissions, String url) {
        if (permissions == null || permissions.isEmpty()) {
            return false;
        }
        return PatternMatchUtils.simpleMatch(permissions.toArray(new String[0]), url);
    }

    /**
     * 判断当前请求路径是否命中免鉴权白名单。
     *
     * @param requestUri 请求 URI
     * @return 命中返回 {@code true}，否则返回 {@code false}
     */
    private boolean isIgnoredUrl(String requestUri) {
        if (ignoredUrlsProperties == null || ignoredUrlsProperties.getUrls() == null || requestUri == null) {
            return false;
        }
        for (String url : ignoredUrlsProperties.getUrls()) {
            if (PatternMatchUtils.simpleMatch(url, requestUri)) {
                return true;
            }
        }
        return false;
    }

    /**
     * 解析 JWT 并校验 Redis 中的商家端会话存活态。
     *
     * @param jwt      请求头携带的访问令牌
     * @param response HTTP 响应对象
     * @return 认证通过返回封装后的认证令牌；令牌无效或已注销时写出 401 并返回 {@code null}
     */
    private UsernamePasswordAuthenticationToken getAuthentication(String jwt, HttpServletResponse response) {
        try {
            Claims claims =
                    Jwts.parser()
                            .verifyWith(SecretKeyUtil.generalKeyByDecoders())
                            .build()
                            .parseSignedClaims(jwt)
                            .getPayload();
            Object userContext = claims.get(SecurityEnum.USER_CONTEXT.getValue());
            if (userContext == null) {
                outputInvalidToken(response);
                return null;
            }
            AuthUser authUser = JsonUtil.fromJson(userContext.toString(), AuthUser.class);
            if (authUser == null || authUser.getRole() == null || StrUtil.isBlank(authUser.getId())) {
                outputInvalidToken(response);
                return null;
            }

            // 校验 redis 中是否有有效会话
            if (cache.hasKey(CachePrefix.ACCESS_TOKEN.getPrefix(UserEnums.STORE, authUser.getId()) + jwt)) {
                List<GrantedAuthority> auths = new ArrayList<>();
                auths.add(new SimpleGrantedAuthority("ROLE_" + authUser.getRole().name()));
                UsernamePasswordAuthenticationToken authentication =
                        new UsernamePasswordAuthenticationToken(authUser.getUsername(), null, auths);
                authentication.setDetails(authUser);
                return authentication;
            }
            outputInvalidToken(response);
            return null;
        } catch (ExpiredJwtException e) {
            log.debug("user token expired: {}", e.getMessage());
        } catch (JwtException e) {
            log.warn("user token invalid: {}", e.getMessage());
        } catch (Exception e) {
            log.error("user analysis exception:", e);
        }
        outputInvalidToken(response);
        return null;
    }

    /**
     * 向客户端写出登录失效的 401 响应。
     *
     * @param response HTTP 响应对象
     */
    private void outputInvalidToken(HttpServletResponse response) {
        if (!response.isCommitted()) {
            ResponseUtil.output(response, HttpServletResponse.SC_UNAUTHORIZED,
                    ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "登录已失效，请重新登录"));
        }
    }

    /**
     * 自定义权限过滤（当非超管店员缺失记录或权限缓存为空时，按空权限集合拒绝访问而非抛出 NPE）。
     *
     * @param request        请求
     * @param response       响应
     * @param authentication 用户信息
     * @throws NoPermissionException 无权访问当前接口时抛出
     */
    @SuppressWarnings("unchecked")
    private void customAuthentication(HttpServletRequest request, HttpServletResponse response,
                                      UsernamePasswordAuthenticationToken authentication) throws NoPermissionException {
        AuthUser authUser = (AuthUser) authentication.getDetails();
        String requestUrl = request.getRequestURI();

        // 如果不是超级管理员，则鉴权
        if (Boolean.FALSE.equals(authUser.getIsSuper())) {
            String permissionCacheKey = CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.STORE) + authUser.getId();
            Map<String, List<String>> permission =
                    (Map<String, List<String>>) cache.get(permissionCacheKey);
            if (permission == null || permission.isEmpty()) {
                Clerk clerk = clerkService.getClerkByMemberId(authUser.getId());
                if (clerk != null) {
                    permission = storeTokenGenerate.permissionList(
                            storeMenuRoleService.findAllMenu(clerk.getId(), authUser.getId()));
                    if (permission != null) {
                        cache.put(permissionCacheKey, permission);
                    }
                }
            }
            if (permission == null) {
                permission = Collections.emptyMap();
            }

            // 获取数据(GET 请求)权限
            if (RequestMethod.GET.name().equals(request.getMethod())) {
                if (!match(permission.get(PermissionEnum.SUPER.name()), requestUrl)
                        && !match(permission.get(PermissionEnum.QUERY.name()), requestUrl)) {
                    ResponseUtil.output(response, HttpServletResponse.SC_FORBIDDEN,
                            ResponseUtil.resultMap(false, HttpServletResponse.SC_FORBIDDEN, "权限不足"));
                    log.error("当前请求路径：{},所拥有权限：{}", requestUrl, JSONUtil.toJsonStr(permission));
                    throw new NoPermissionException("权限不足");
                }
            } else {
                // 非 GET 请求（数据操作）判定鉴权
                if (!match(permission.get(PermissionEnum.SUPER.name()), requestUrl)) {
                    ResponseUtil.output(response, HttpServletResponse.SC_FORBIDDEN,
                            ResponseUtil.resultMap(false, HttpServletResponse.SC_FORBIDDEN, "权限不足"));
                    log.error("当前请求路径：{},所拥有权限：{}", requestUrl, JSONUtil.toJsonStr(permission));
                    throw new NoPermissionException("权限不足");
                }
            }
        }
    }
}
