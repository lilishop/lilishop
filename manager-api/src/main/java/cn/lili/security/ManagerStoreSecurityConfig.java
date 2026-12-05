package cn.lili.security;

import cn.lili.cache.Cache;
import cn.lili.common.properties.IgnoredUrlsProperties;
import cn.lili.common.security.CustomAccessDeniedHandler;
import cn.lili.common.utils.ResponseUtil;
import cn.lili.modules.member.service.ClerkService;
import cn.lili.modules.member.service.StoreMenuRoleService;
import cn.lili.modules.member.token.StoreTokenGenerate;
import cn.lili.modules.permission.service.MenuService;
import cn.lili.modules.system.token.ManagerTokenGenerate;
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
 * 平台管理端（{@code /manager/**}）与商家端（{@code /store/**}）API 安全配置。
 * <p>按匹配优先级编排三条无状态安全过滤链：
 * <ol>
 *     <li>{@code @Order(20)}：拦截 {@code /store/**}，挂载 {@link StoreAuthenticationFilter} 完成商家 JWT 认证与菜单权限校验；</li>
 *     <li>{@code @Order(30)}：拦截 {@code /manager/**}，挂载 {@link ManagerAuthenticationFilter} 完成平台管理员 JWT 认证与菜单权限校验；</li>
 *     <li>{@code @Order(100)}：兜底链，仅放行白名单、健康检查与静态文件，其余未知路由一律默认拒绝（{@code denyAll}）。</li>
 * </ol>
 * 认证失败或令牌失效统一返回 HTTP 401，已认证但无权限统一由 {@link CustomAccessDeniedHandler} 返回 HTTP 403。
 */
@Configuration
@EnableWebSecurity
@EnableMethodSecurity(prePostEnabled = true)
@RequiredArgsConstructor
public class ManagerStoreSecurityConfig {

    /** 免鉴权路径白名单配置 */
    private final IgnoredUrlsProperties ignoredUrlsProperties;
    /** 已认证但无访问权限时的 403 拒绝响应处理器 */
    private final CustomAccessDeniedHandler accessDeniedHandler;
    /** 缓存服务，用于校验登录令牌存活态与权限缓存 */
    private final Cache<String> cache;
    /** 跨域规则配置源 */
    private final CorsConfigurationSource corsConfigurationSource;
    /** 商家端令牌生成与权限组装器 */
    private final StoreTokenGenerate storeTokenGenerate;
    /** 店铺菜单角色服务 */
    private final StoreMenuRoleService storeMenuRoleService;
    /** 店员服务，用于查询非超管店员的菜单权限归属 */
    private final ClerkService clerkService;
    /** 平台管理端菜单权限服务 */
    private final MenuService menuService;
    /** 平台管理端令牌生成与权限组装器 */
    private final ManagerTokenGenerate managerTokenGenerate;

    /**
     * 暴露 Spring Security 认证管理器，供商家端与管理端认证过滤器构造使用。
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
     * 配置商家端（{@code /store/**}）无状态安全过滤链。
     * 放行白名单路径，其余请求均需通过 {@link StoreAuthenticationFilter} 的令牌与店员菜单权限校验。
     *
     * @param http        HTTP 安全构建器
     * @param authManager 认证管理器
     * @return 商家端安全过滤链
     * @throws Exception 安全链构建失败时抛出
     */
    @Bean
    @Order(20)
    public SecurityFilterChain storeSecurityFilterChain(HttpSecurity http,
                                                        AuthenticationManager authManager) throws Exception {
        String[] ignored = ignoredUrlsProperties.getUrls().toArray(new String[0]);
        http.securityMatcher("/store/**")
            .authorizeHttpRequests(a -> a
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
            .addFilter(new StoreAuthenticationFilter(authManager, storeTokenGenerate,
                    storeMenuRoleService, clerkService, cache, ignoredUrlsProperties));
        return http.build();
    }

    /**
     * 配置平台管理端（{@code /manager/**}）无状态安全过滤链。
     * 放行白名单路径，其余请求均需通过 {@link ManagerAuthenticationFilter} 的令牌与管理员菜单权限校验。
     *
     * @param http        HTTP 安全构建器
     * @param authManager 认证管理器
     * @return 平台管理端安全过滤链
     * @throws Exception 安全链构建失败时抛出
     */
    @Bean
    @Order(30)
    public SecurityFilterChain managerSecurityFilterChain(HttpSecurity http,
                                                          AuthenticationManager authManager) throws Exception {
        http.securityMatcher("/manager/**")
            .headers(h -> h.frameOptions(f -> f.disable()))
            .authorizeHttpRequests(a -> {
                for (String url : ignoredUrlsProperties.getUrls()) {
                    a.requestMatchers(url).permitAll();
                }
                a.anyRequest().authenticated();
            })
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
            .addFilter(new ManagerAuthenticationFilter(authManager, menuService,
                    managerTokenGenerate, cache, ignoredUrlsProperties));
        return http.build();
    }

    /**
     * 配置兜底安全过滤链，处理未命中 {@code /store/**} 与 {@code /manager/**} 的其他路径。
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
