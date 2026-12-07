package cn.lili.common.security;

import cn.lili.common.properties.CorsProperties;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.web.cors.CorsConfiguration;
import org.springframework.web.cors.CorsConfigurationSource;

import java.util.Arrays;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * CORS 跨域配置单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class SecurityBeanCorsTest {

    /** 默认配置放行任意业务来源且关闭 allowCredentials，兼顾开箱可用与防凭证反射风险。 */
    @Test
    void defaultCors_allowsAnyOriginWithoutCredentials() {
        SecurityBean securityBean = new SecurityBean();
        CorsConfigurationSource source = securityBean.corsConfigurationSource(new CorsProperties());
        CorsConfiguration config = source.getCorsConfiguration(new MockHttpServletRequest("GET", "/buyer/goods"));

        assertNotNull(config);
        assertFalse(Boolean.TRUE.equals(config.getAllowCredentials()));
        assertEquals("*", config.checkOrigin("http://localhost:10000"));
        assertEquals("*", config.checkOrigin("https://admin.example.com"));
    }

    /** 显式配置域名白名单时仅放行白名单来源，并忽略空白配置项。 */
    @Test
    void customCors_appliesConfiguredAllowlistAndIgnoresBlankEntries() {
        CorsProperties properties = new CorsProperties();
        properties.setAllowedOriginPatterns(Arrays.asList("  https://shop.example.com  ", "", "   "));

        SecurityBean securityBean = new SecurityBean();
        CorsConfigurationSource source = securityBean.corsConfigurationSource(properties);
        CorsConfiguration config = source.getCorsConfiguration(new MockHttpServletRequest("GET", "/manager/order"));

        assertNotNull(config);
        assertEquals("https://shop.example.com", config.checkOrigin("https://shop.example.com"));
        assertNull(config.checkOrigin("http://localhost:10000"));
    }
}
