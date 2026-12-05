package cn.lili.common.security;

import cn.lili.common.properties.CorsProperties;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.web.cors.CorsConfiguration;
import org.springframework.web.cors.CorsConfigurationSource;

import java.util.Arrays;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * CORS 白名单配置单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class SecurityBeanCorsTest {

    @Test
    void defaultCors_allowsLocalDevOriginsAndRejectsArbitraryExternalOrigin() {
        SecurityBean securityBean = new SecurityBean();
        CorsConfigurationSource source = securityBean.corsConfigurationSource(new CorsProperties());
        CorsConfiguration config = source.getCorsConfiguration(new MockHttpServletRequest("GET", "/buyer/goods"));

        assertNotNull(config);
        assertEquals("http://localhost:10000", config.checkOrigin("http://localhost:10000"));
        assertEquals("http://127.0.0.1:10003", config.checkOrigin("http://127.0.0.1:10003"));
        assertNull(config.checkOrigin("https://evil.example.com"));
    }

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
