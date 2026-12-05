package cn.lili.security;

import cn.lili.cache.Cache;
import cn.lili.common.properties.IgnoredUrlsProperties;
import cn.lili.common.security.CustomAccessDeniedHandler;
import cn.lili.common.utils.ResponseUtil;
import jakarta.servlet.http.HttpServletResponse;
import lombok.RequiredArgsConstructor;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.annotation.Order;
import org.springframework.http.HttpMethod;
import org.springframework.security.authentication.AuthenticationManager;
import org.springframework.security.config.annotation.authentication.configuration.AuthenticationConfiguration;
import org.springframework.security.config.annotation.method.configuration.EnableMethodSecurity;
import org.springframework.security.config.annotation.web.builders.HttpSecurity;
import org.springframework.security.config.annotation.web.configuration.EnableWebSecurity;
import org.springframework.security.config.http.SessionCreationPolicy;
import org.springframework.security.web.SecurityFilterChain;
import org.springframework.web.cors.CorsConfigurationSource;

/**
 * 买家端（{@code /buyer/**}）API 安全配置。
 * <p>按匹配优先级编排两条无状态安全过滤链：
 * <ol>
 *     <li>{@code @Order(10)}：拦截 {@code /buyer/**}，放行白名单与指定只读营销公开接口，其余请求挂载 {@link BuyerAuthenticationFilter} 校验会员 JWT 与 Redis 会话；</li>
 *     <li>{@code @Order(100)}：兜底链，仅放行白名单、错误页、健康检查与本地静态文件前缀，其余未知路由一律默认拒绝（{@code denyAll}）。</li>
 * </ol>
 * 未登录或令牌失效统一返回 HTTP 401，已认证但无权限统一由 {@link CustomAccessDeniedHandler} 返回 HTTP 403。
 */
@Configuration
@EnableWebSecurity
@EnableMethodSecurity(prePostEnabled = true)
@RequiredArgsConstructor
public class BuyerSecurityConfig {

    /** 仅公开单个礼包的 GET 详情浏览；领取路径多一层 receive，仍须登录校验 */
    static final String COUPON_PACKAGE_DETAIL_PATH = "/buyer/promotion/coupon/package/{id}";
    /** 仅公开积分兑券活动列表 GET 浏览；兑换与本人记录仍须登录校验 */
    static final String POINTS_COUPON_LIST_PATH = "/buyer/promotion/pointsCoupon";

    /** 免鉴权路径白名单配置 */
    private final IgnoredUrlsProperties ignoredUrlsProperties;
    /** 已认证但无访问权限时的 403 拒绝响应处理器 */
    private final CustomAccessDeniedHandler accessDeniedHandler;
    /** 缓存服务，用于校验会员访问令牌存活态 */
    private final Cache<String> cache;
    /** 跨域规则配置源 */
    private final CorsConfigurationSource corsConfigurationSource;

    /**
     * 暴露 Spring Security 认证管理器，供买家端认证过滤器构造使用。
     *
     * @param cfg Spring Security 认证配置
     * @return 认证管理器
     * @throws Exception 获取认证管理器失败时抛出
     */
    @Bean
    public AuthenticationManager authenticationManager(AuthenticationConfiguration cfg) throws Exception {
        return cfg.getAuthenticationManager();
    }

    /**
     * 配置买家端（{@code /buyer/**}）无状态安全过滤链。
     * 仅对礼包详情与积分兑券列表开放匿名 GET 浏览并放行白名单路径，其余请求均需通过 {@link BuyerAuthenticationFilter} 会员令牌认证。
     *
     * @param http        HTTP 安全构建器
     * @param authManager 认证管理器
     * @return 买家端安全过滤链
     * @throws Exception 安全链构建失败时抛出
     */
    @Bean
    @Order(10)
    public SecurityFilterChain buyerSecurityFilterChain(HttpSecurity http,
                                                        AuthenticationManager authManager) throws Exception {
        String[] ignored = ignoredUrlsProperties.getUrls().toArray(new String[0]);
        http.securityMatcher("/buyer/**")
            .authorizeHttpRequests(a -> a
                .requestMatchers(HttpMethod.GET, COUPON_PACKAGE_DETAIL_PATH, POINTS_COUPON_LIST_PATH).permitAll()
                .requestMatchers(ignored).permitAll()
                .anyRequest().authenticated())
            .headers(h -> h.frameOptions(f -> f.disable()))
            .logout(l -> l.permitAll())
            .cors(c -> c.configurationSource(corsConfigurationSource))
            .csrf(c -> c.disable())
            .sessionManagement(s -> s.sessionCreationPolicy(SessionCreationPolicy.STATELESS))
            .exceptionHandling(e -> e
                .accessDeniedHandler(accessDeniedHandler)
                .authenticationEntryPoint((req, res, ex) ->
                    ResponseUtil.output(res, HttpServletResponse.SC_UNAUTHORIZED,
                        ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "未登录或token失效"))))
            .formLogin(f -> f.disable())
            .httpBasic(b -> b.disable())
            .addFilter(new BuyerAuthenticationFilter(authManager, cache, ignoredUrlsProperties));
        return http.build();
    }

    /**
     * 配置兜底安全过滤链，处理未命中 {@code /buyer/**} 的其他路径。
     * 仅放行白名单、错误页、健康检查端点及本地静态文件前缀，其余未知路由一律默认拒绝（Fail-Closed）。
     *
     * @param http HTTP 安全构建器
     * @return 兜底安全过滤链
     * @throws Exception 安全链构建失败时抛出
     */
    @Bean
    @Order(100)
    public SecurityFilterChain commonSecurityFilterChain(HttpSecurity http) throws Exception {
        String[] ignored = ignoredUrlsProperties.getUrls().toArray(new String[0]);
        http
            .headers(h -> h.frameOptions(f -> f.disable()))
            .authorizeHttpRequests(a -> a
                .requestMatchers(ignored).permitAll()
                .requestMatchers("/error", "/actuator/health", "/actuator/health/**", "/files/**").permitAll()
                .anyRequest().denyAll())
            .cors(c -> c.configurationSource(corsConfigurationSource))
            .csrf(c -> c.disable())
            .sessionManagement(s -> s.sessionCreationPolicy(SessionCreationPolicy.STATELESS))
            .exceptionHandling(e -> e
                .accessDeniedHandler(accessDeniedHandler)
                .authenticationEntryPoint((req, res, ex) ->
                    ResponseUtil.output(res, HttpServletResponse.SC_UNAUTHORIZED,
                        ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "未登录或token失效"))))
            .formLogin(f -> f.disable())
            .httpBasic(b -> b.disable());
        return http.build();
    }
}
