package cn.lili.common.security;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.properties.CorsProperties;
import lombok.extern.slf4j.Slf4j;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnWebApplication;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.security.core.userdetails.UserDetailsService;
import org.springframework.security.core.userdetails.UsernameNotFoundException;
import org.springframework.security.crypto.bcrypt.BCryptPasswordEncoder;
import org.springframework.web.cors.CorsConfiguration;
import org.springframework.web.cors.CorsConfigurationSource;
import org.springframework.web.cors.UrlBasedCorsConfigurationSource;

import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;

/**
 * SecurityBean
 *
 * @author Chopper
 * @version v1.0
 * @since 2020-11-14 15:03
 */
@Slf4j
@Configuration
@EnableConfigurationProperties(CorsProperties.class)
public class SecurityBean {

    @Bean
    public BCryptPasswordEncoder passwordEncoder() {
        return new BCryptPasswordEncoder();
    }

    /**
     * JWT 认证不依赖 Spring Security 默认内存用户，提供占位 Bean 避免自动生成随机密码。
     *
     * @return 占位用户加载服务
     */
    @Bean
    @ConditionalOnWebApplication(type = ConditionalOnWebApplication.Type.SERVLET)
    @ConditionalOnMissingBean(UserDetailsService.class)
    public UserDetailsService userDetailsService() {
        return username -> {
            throw new UsernameNotFoundException(username);
        };
    }

    /**
     * 定义跨域配置（默认放行来源且关闭 {@code allowCredentials}，可按需通过 {@link CorsProperties} 收敛域名白名单）。
     *
     * @param corsProperties 跨域配置属性
     * @return 跨域配置源 Bean
     */
    @Bean
    CorsConfigurationSource corsConfigurationSource(CorsProperties corsProperties) {
        UrlBasedCorsConfigurationSource source = new UrlBasedCorsConfigurationSource();
        CorsConfiguration config = new CorsConfiguration();
        List<String> origins = sanitizeList(corsProperties.getAllowedOriginPatterns());
        List<String> methods = sanitizeList(corsProperties.getAllowedMethods());
        List<String> headers = sanitizeList(corsProperties.getAllowedHeaders());

        if (corsProperties.isAllowCredentials() && origins.contains(CorsConfiguration.ALL)) {
            log.warn("检测到 lili.security.cors.allowed-origin-patterns 包含通配符 '*' 且 allowCredentials=true，生产环境请收敛为具体域名白名单");
        }

        config.setAllowCredentials(corsProperties.isAllowCredentials());
        if (!corsProperties.isAllowCredentials()
                && origins.size() == 1
                && CorsConfiguration.ALL.equals(origins.get(0))) {
            config.setAllowedOrigins(origins);
        } else {
            config.setAllowedOriginPatterns(origins);
        }
        config.setAllowedMethods(methods);
        config.setAllowedHeaders(headers);
        config.setMaxAge(corsProperties.getMaxAge());
        source.registerCorsConfiguration("/**", config);
        return source;
    }

    /**
     * 过滤配置列表中的空白项并去除首尾空格。
     *
     * @param items 原始配置列表
     * @return 清洗后的非空配置列表
     */
    private List<String> sanitizeList(List<String> items) {
        if (items == null || items.isEmpty()) {
            return Collections.emptyList();
        }
        return items.stream()
                .filter(CharSequenceUtil::isNotBlank)
                .map(String::trim)
                .collect(Collectors.toList());
    }
}
