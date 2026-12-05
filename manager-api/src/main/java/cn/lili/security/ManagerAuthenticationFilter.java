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
import cn.lili.modules.permission.service.MenuService;
import cn.lili.modules.system.token.ManagerTokenGenerate;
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
import java.util.List;
import java.util.Map;

/**
 * 平台管理端请求认证与菜单权限过滤器。
 * <p>执行顺序与状态码约定：
 * <ol>
 *     <li>命中免鉴权白名单（{@link IgnoredUrlsProperties}）时直接放行，避免携带失效令牌访问登录/刷新接口被误拦；</li>
 *     <li>未携带 {@code accessToken} 时交由后续 Spring Security 授权链判定（受保护接口由入口点返回 HTTP 401）；</li>
 *     <li>校验 JWT 签名、有效期及 Redis 会话存活态，无效或已注销时直接写出 HTTP 401；</li>
 *     <li>非超级管理员按菜单权限集合校验接口访问权（GET 校验 {@code SUPER/QUERY}，写操作仅校验 {@code SUPER}），越权时写出 HTTP 403。</li>
 * </ol>
 *
 * @author Chopper
 */
@Slf4j
public class ManagerAuthenticationFilter extends BasicAuthenticationFilter {

    /** 缓存服务，用于校验管理员令牌存活态及读写菜单权限缓存 */
    private final Cache cache;

    /** 平台管理端菜单权限服务 */
    public final MenuService menuService;

    /** 平台管理端令牌生成与菜单权限集合组装器 */
    private final ManagerTokenGenerate managerTokenGenerate;

    /** 免鉴权路径白名单配置 */
    private final IgnoredUrlsProperties ignoredUrlsProperties;

    /**
     * 构造平台管理端认证与权限过滤器。
     *
     * @param authenticationManager 认证管理器
     * @param menuService           平台管理端菜单权限服务
     * @param managerTokenGenerate  管理端令牌与权限组装器
     * @param cache                 缓存服务
     * @param ignoredUrlsProperties 免鉴权路径白名单配置
     */
    public ManagerAuthenticationFilter(AuthenticationManager authenticationManager,
                                       MenuService menuService,
                                       ManagerTokenGenerate managerTokenGenerate,
                                       Cache cache,
                                       IgnoredUrlsProperties ignoredUrlsProperties) {
        super(authenticationManager);
        this.cache = cache;
        this.menuService = menuService;
        this.managerTokenGenerate = managerTokenGenerate;
        this.ignoredUrlsProperties = ignoredUrlsProperties;
    }

    /**
     * 拦截 {@code /manager/**} 请求，完成白名单跳过、JWT 会话校验及管理员菜单权限过滤。
     *
     * @param request  HTTP 请求
     * @param response HTTP 响应
     * @param chain    过滤器链
     * @throws IOException      写出响应或放行发生 I/O 异常时抛出
     * @throws ServletException 过滤器链处理异常时抛出
     */
    @Override
    protected void doFilterInternal(HttpServletRequest request,
                                    HttpServletResponse response,
                                    FilterChain chain) throws IOException, ServletException {

        // 忽略无需鉴权的路径，直接放行
        String requestUri = request.getRequestURI();
        for (String url : ignoredUrlsProperties.getUrls()) {
            if (PatternMatchUtils.simpleMatch(url, requestUri)) {
                chain.doFilter(request, response);
                return;
            }
        }

        // 从 header 中获取 jwt
        String jwt = request.getHeader(SecurityEnum.HEADER_TOKEN.getValue());
        // 如果没有 token 则放行交由后续授权链判定
        if (StrUtil.isBlank(jwt)) {
            chain.doFilter(request, response);
            return;
        }

        UsernamePasswordAuthenticationToken authentication = getAuthentication(jwt, response);
        if (authentication != null) {
            try {
                customAuthentication(request, response, authentication);
                SecurityContextHolder.getContext().setAuthentication(authentication);
            } catch (NoPermissionException e) {
                return;
            }
            chain.doFilter(request, response);
        } else {
            if (!response.isCommitted()) {
                ResponseUtil.output(response, HttpServletResponse.SC_UNAUTHORIZED,
                        ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "登录已失效，请重新登录"));
            }
            return;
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
     * 校验非超级管理员的菜单接口权限。
     * 优先读取 Redis 权限缓存，未命中时回源查询管理员菜单并回填缓存；
     * GET 请求允许命中 {@code SUPER} 或 {@code QUERY}，非 GET 写请求仅允许命中 {@code SUPER}，无权限时写出 HTTP 403。
     *
     * @param request        HTTP 请求
     * @param response       HTTP 响应
     * @param authentication 已通过令牌认证的用户凭证
     * @throws NoPermissionException 无权访问当前接口时抛出以中止过滤链
     */
    private void customAuthentication(HttpServletRequest request,
                                      HttpServletResponse response,
                                      UsernamePasswordAuthenticationToken authentication) throws NoPermissionException {
        AuthUser authUser = (AuthUser) authentication.getDetails();
        String requestUrl = request.getRequestURI();

        // 如果不是超级管理员，则鉴权
        if (Boolean.FALSE.equals(authUser.getIsSuper())) {
            String permissionCacheKey = CachePrefix.PERMISSION_LIST.getPrefix(UserEnums.MANAGER) + authUser.getId();
            // 获取缓存中的权限
            Map<String, List<String>> permission =
                    (Map<String, List<String>>) cache.get(permissionCacheKey);
            if (permission == null || permission.isEmpty()) {
                permission = managerTokenGenerate.permissionList(this.menuService.findAllMenu(authUser.getId()));
                cache.put(permissionCacheKey, permission);
            }
            // 获取数据(GET 请求)权限
            if (request.getMethod().equals(RequestMethod.GET.name())) {
                if (match(permission.get(PermissionEnum.SUPER.name()), requestUrl) ||
                        match(permission.get(PermissionEnum.QUERY.name()), requestUrl)) {
                } else {
                    ResponseUtil.output(response, HttpServletResponse.SC_FORBIDDEN,
                            ResponseUtil.resultMap(false, HttpServletResponse.SC_FORBIDDEN, "权限不足"));
                    log.error("当前请求路径：{},所拥有权限：{}", requestUrl, JSONUtil.toJsonStr(permission));
                    throw new NoPermissionException("权限不足");
                }
            } else {
                if (!match(permission.get(PermissionEnum.SUPER.name()), requestUrl)) {
                    ResponseUtil.output(response, HttpServletResponse.SC_FORBIDDEN,
                            ResponseUtil.resultMap(false, HttpServletResponse.SC_FORBIDDEN, "权限不足"));
                    log.error("当前请求路径：{},所拥有权限：{}", requestUrl, JSONUtil.toJsonStr(permission));
                    throw new NoPermissionException("权限不足");
                }
            }
        }
    }

    /**
     * 解析 JWT 访问令牌并校验 Redis 中的管理端会话存活态。
     * 令牌过期、验签失败或会话已注销时直接向客户端写出 HTTP 401 响应并返回 {@code null}。
     *
     * @param jwt      请求头携带的访问令牌
     * @param response HTTP 响应
     * @return 认证通过返回封装后的认证主体；令牌无效或失效时返回 {@code null}
     */
    private UsernamePasswordAuthenticationToken getAuthentication(String jwt, HttpServletResponse response) {

        try {
            Claims claims =
                    Jwts.parser()
                            .verifyWith(SecretKeyUtil.generalKeyByDecoders())
                            .build()
                            .parseSignedClaims(jwt)
                            .getPayload();
            // 获取存储在 claims 中的用户信息
            String json = claims.get(SecurityEnum.USER_CONTEXT.getValue()).toString();
            AuthUser authUser = JsonUtil.fromJson(json, AuthUser.class);

            // 校验 redis 中是否有有效会话
            if (cache.hasKey(CachePrefix.ACCESS_TOKEN.getPrefix(UserEnums.MANAGER, authUser.getId()) + jwt)) {
                List<GrantedAuthority> auths = new ArrayList<>();
                auths.add(new SimpleGrantedAuthority("ROLE_" + authUser.getRole().name()));
                UsernamePasswordAuthenticationToken authentication = new UsernamePasswordAuthenticationToken(authUser.getUsername(), null, auths);
                authentication.setDetails(authUser);
                return authentication;
            }
            ResponseUtil.output(response, HttpServletResponse.SC_UNAUTHORIZED,
                    ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "登录已失效，请重新登录"));
            return null;
        } catch (ExpiredJwtException e) {
            log.debug("user token expired: {}", e.getMessage());
            ResponseUtil.output(response, HttpServletResponse.SC_UNAUTHORIZED,
                    ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "登录已失效，请重新登录"));
        } catch (JwtException e) {
            log.warn("user token invalid: {}", e.getMessage());
            ResponseUtil.output(response, HttpServletResponse.SC_UNAUTHORIZED,
                    ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "登录已失效，请重新登录"));
        } catch (Exception e) {
            log.error("other exception:", e);
        }
        return null;
    }
}
