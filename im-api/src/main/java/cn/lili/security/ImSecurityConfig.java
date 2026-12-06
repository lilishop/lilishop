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
import org.springframework.security.authentication.AuthenticationManager;
import org.springframework.security.config.annotation.authentication.configuration.AuthenticationConfiguration;
import org.springframework.security.config.annotation.method.configuration.EnableMethodSecurity;
import org.springframework.security.config.annotation.web.builders.HttpSecurity;
import org.springframework.security.config.annotation.web.configuration.EnableWebSecurity;
import org.springframework.security.config.http.SessionCreationPolicy;
import org.springframework.security.web.SecurityFilterChain;
import org.springframework.web.cors.CorsConfigurationSource;

/**
 * IM / 客服 API 安全配置。
 * <p>按匹配优先级编排两条无状态安全过滤链：
 * <ol>
 *     <li>{@code @Order(1)}：拦截 {@code /im/**}、{@code /seat/**}、{@code /store/seat/**}、{@code /manager/seat/**} 与 {@code /lili/webSocket/**}，
 *         放行白名单、坐席登录及 WebSocket 握手入口（握手阶段由 {@code WebSocketServer} 独立校验令牌），其余请求经 {@link ImAuthenticationFilter} 认证；</li>
 *     <li>{@code @Order(100)}：兜底链，仅放行白名单、错误页、健康检查与本地静态文件前缀，其余未知路由一律默认拒绝（{@code denyAll}）。</li>
 * </ol>
 * 未登录或令牌失效统一返回 HTTP 401，已认证但无权限统一由 {@link CustomAccessDeniedHandler} 返回 HTTP 403。
 *
 * @author Chopper
 * @since 2022-02-10
 */
@Configuration
@EnableWebSecurity
@EnableMethodSecurity(prePostEnabled = true)
@RequiredArgsConstructor
public class ImSecurityConfig {

    /** 免鉴权路径白名单配置 */
    private final IgnoredUrlsProperties ignoredUrlsProperties;
    /** 已认证但无访问权限时的 403 拒绝响应处理器 */
    private final CustomAccessDeniedHandler accessDeniedHandler;
    /** 跨域规则配置源 */
    private final CorsConfigurationSource corsConfigurationSource;
    /** 缓存服务，用于校验 IM 访问令牌会话存活态 */
    private final Cache cache;

    /**
     * 暴露 Spring Security 认证管理器，供 IM 认证过滤器构造使用。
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
     * 配置 IM 客服业务接口与 WebSocket 入口的无状态安全过滤链。
     * 放行白名单、坐席登录入口及 WebSocket 握手路径，其余请求均需通过 {@link ImAuthenticationFilter} 令牌认证。
     *
     * @param http        HTTP 安全构建器
     * @param authManager 认证管理器
     * @return IM 安全过滤链
     * @throws Exception 安全链构建失败时抛出
     */
    @Bean
    @Order(1)
    public SecurityFilterChain imSecurityFilterChain(HttpSecurity http,
                                                     AuthenticationManager authManager) throws Exception {
        String[] ignored = ignoredUrlsProperties != null && ignoredUrlsProperties.getUrls() != null
                ? ignoredUrlsProperties.getUrls().toArray(new String[0])
                : new String[0];

        http.securityMatcher("/im/**", "/seat/**", "/store/seat/**", "/manager/seat/**", "/lili/webSocket", "/lili/webSocket/**")
            .headers(h -> h.frameOptions(f -> f.disable()))
            .authorizeHttpRequests(a -> a
                .requestMatchers(ignored).permitAll()
                .requestMatchers("/lili/webSocket", "/lili/webSocket/**").permitAll()
                .requestMatchers("/seat/login/**").permitAll()
                .anyRequest().authenticated())
            .cors(c -> c.configurationSource(corsConfigurationSource))
            .csrf(csrf -> csrf.disable())
            .sessionManagement(s -> s.sessionCreationPolicy(SessionCreationPolicy.STATELESS))
            .exceptionHandling(e -> e
                .accessDeniedHandler(accessDeniedHandler)
                .authenticationEntryPoint((req, res, ex) ->
                    ResponseUtil.output(res, HttpServletResponse.SC_UNAUTHORIZED,
                        ResponseUtil.resultMap(false, HttpServletResponse.SC_UNAUTHORIZED, "未登录或token失效"))))
            .formLogin(f -> f.disable())
            .httpBasic(b -> b.disable())
            .addFilter(new ImAuthenticationFilter(authManager, cache, ignoredUrlsProperties));
        return http.build();
    }

    /**
     * 配置兜底安全过滤链，处理未命中 IM 业务前缀的其他路径。
     * 仅放行白名单、错误页、健康检查端点及本地静态文件前缀，其余未知路由一律默认拒绝（Fail-Closed）。
     *
     * @param http HTTP 安全构建器
     * @return 兜底安全过滤链
     * @throws Exception 安全链构建失败时抛出
     */
    @Bean
    @Order(100)
    public SecurityFilterChain commonSecurityFilterChain(HttpSecurity http) throws Exception {
        String[] ignored = ignoredUrlsProperties != null && ignoredUrlsProperties.getUrls() != null
                ? ignoredUrlsProperties.getUrls().toArray(new String[0])
                : new String[0];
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
