package cn.lili.security;

import cn.hutool.core.util.StrUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.properties.IgnoredUrlsProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.SecurityEnum;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.security.token.SecretKeyUtil;
import cn.lili.common.utils.ResponseUtil;
import cn.lili.common.utils.JsonUtil;
import io.jsonwebtoken.Claims;
import io.jsonwebtoken.ExpiredJwtException;
import io.jsonwebtoken.JwtException;
import io.jsonwebtoken.Jwts;
import lombok.extern.slf4j.Slf4j;
import org.springframework.security.authentication.AuthenticationManager;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.core.GrantedAuthority;
import org.springframework.security.core.authority.SimpleGrantedAuthority;
import org.springframework.security.core.context.SecurityContextHolder;
import org.springframework.security.web.authentication.www.BasicAuthenticationFilter;
import org.springframework.util.PatternMatchUtils;

import jakarta.servlet.FilterChain;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import java.io.IOException;
import java.util.ArrayList;
import java.util.List;


/**
 * 买家端请求认证过滤器，负责校验会员 JWT 令牌与 Redis 会话存活态。
 * <p>执行顺序与状态码约定：
 * <ol>
 *     <li>对礼包 GET 详情路径及免鉴权白名单（{@link IgnoredUrlsProperties}）直接放行，避免游客或携带旧令牌访问公开/刷新接口被误拦；</li>
 *     <li>未携带 {@code accessToken} 时交由后续 Spring Security 授权链判定（受保护接口由入口点返回 HTTP 401）；</li>
 *     <li>校验 JWT 签名、有效期及 Redis 会员会话存活态，认证通过后写入安全上下文，无效或已注销时直接写出 HTTP 401。</li>
 * </ol>
 *
 * @author Chopper
 * @version v4.1
 * @since 2020/11/17 3:37 下午
 */
@Slf4j
public class BuyerAuthenticationFilter extends BasicAuthenticationFilter {

    /** 公开详情路径 Ant 风格匹配器 */
    private static final org.springframework.util.AntPathMatcher PUBLIC_PATH_MATCHER = new org.springframework.util.AntPathMatcher();

    /** 缓存服务，用于校验会员访问令牌存活态 */
    private final Cache cache;

    /** 免鉴权路径白名单配置 */
    private final IgnoredUrlsProperties ignoredUrlsProperties;

    /**
     * 构造买家端认证过滤器。
     *
     * @param authenticationManager 认证管理器
     * @param cache                 缓存服务
     * @param ignoredUrlsProperties 免鉴权路径白名单配置
     */
    public BuyerAuthenticationFilter(AuthenticationManager authenticationManager,
                                     Cache cache,
                                     IgnoredUrlsProperties ignoredUrlsProperties) {
        super(authenticationManager);
        this.cache = cache;
        this.ignoredUrlsProperties = ignoredUrlsProperties;
    }

    /**
     * 拦截 {@code /buyer/**} 请求，完成公开路径与白名单跳过、会员 JWT 解析与 Redis 会话校验。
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

        // 礼包GET详情允许游客及失效Token浏览；仅匹配单个ID，领取接口仍进入认证流程。
        if ("GET".equals(request.getMethod())
                && PUBLIC_PATH_MATCHER.match(BuyerSecurityConfig.COUPON_PACKAGE_DETAIL_PATH, request.getRequestURI())) {
            chain.doFilter(request, response);
            return;
        }

        // 忽略无需鉴权的路径，直接放行（与管理端保持一致）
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

        try {
            UsernamePasswordAuthenticationToken authentication = getAuthentication(jwt, response);
            if (authentication != null) {
                SecurityContextHolder.getContext().setAuthentication(authentication);
                chain.doFilter(request, response);
            } else if (!response.isCommitted()) {
                ResponseUtil.output(response, HttpServletResponse.SC_UNAUTHORIZED,
                        ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "登录已失效，请重新登录"));
            }
        } catch (Exception e) {
            log.error("BuyerAuthenticationFilter-> member authentication exception:", e);
            if (!response.isCommitted()) {
                chain.doFilter(request, response);
            }
        }
    }

    /**
     * 解析会员 JWT 令牌并校验 Redis 中的会话存活态。
     *
     * @param jwt      请求头携带的访问令牌
     * @param response HTTP 响应
     * @return 认证通过返回封装后的认证主体；令牌过期、非法或已注销时返回 {@code null}
     */
    private UsernamePasswordAuthenticationToken getAuthentication(String jwt, HttpServletResponse response) {

        try {
            Claims claims =
                    Jwts.parser()
                            .verifyWith(SecretKeyUtil.generalKeyByDecoders())
                            .build()
                            .parseSignedClaims(jwt)
                            .getPayload();
            // 获取存储在claims中的用户信息
            String json = claims.get(SecurityEnum.USER_CONTEXT.getValue()).toString();
            AuthUser authUser = JsonUtil.fromJson(json, AuthUser.class);

            //校验redis中是否有权限
            if (cache.hasKey(CachePrefix.ACCESS_TOKEN.getPrefix(UserEnums.MEMBER, authUser.getId()) + jwt)) {
                //构造返回信息
                List<GrantedAuthority> auths = new ArrayList<>();
                auths.add(new SimpleGrantedAuthority("ROLE_" + authUser.getRole().name()));
                UsernamePasswordAuthenticationToken authentication = new UsernamePasswordAuthenticationToken(authUser.getUsername(), null, auths);
                authentication.setDetails(authUser);
                return authentication;
            }
        } catch (ExpiredJwtException e) {
            log.debug("user token expired: {}", e.getMessage());
        } catch (JwtException e) {
            log.warn("user token invalid: {}", e.getMessage());
        } catch (Exception e) {
            log.error("user analysis exception:", e);
        }
        return null;
    }

}
