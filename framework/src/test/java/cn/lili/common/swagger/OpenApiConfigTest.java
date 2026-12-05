package cn.lili.common.swagger;

import cn.lili.common.security.enums.SecurityEnum;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.SpecVersion;
import io.swagger.v3.oas.models.security.SecurityScheme;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.info.BuildProperties;

import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * OpenAPI 3.1 基础配置、BuildProperties 版本自动解析与 accessToken 鉴权方案契约单测。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class OpenApiConfigTest {

    /**
     * 验证 OpenAPI 模型声明为 3.1 规范，默认自动从 BuildProperties 读取 pom.xml 版本，并注册全局 accessToken 鉴权方案。
     */
    @Test
    @SuppressWarnings("unchecked")
    void openApiReadsVersionFromBuildPropertiesAndDeclaresAccessTokenScheme() {
        Properties props = new Properties();
        props.setProperty("version", "5.0.2");
        BuildProperties buildProperties = new BuildProperties(props);
        ObjectProvider<BuildProperties> provider = mock(ObjectProvider.class);
        when(provider.getIfAvailable()).thenReturn(buildProperties);

        OpenApiConfig config = new OpenApiConfig();
        OpenAPI openAPI = config.openAPI("lilishop-buyer-api", "", provider);

        assertEquals(SpecVersion.V31, openAPI.getSpecVersion());
        assertNotNull(openAPI.getInfo());
        assertEquals("lilishop-buyer-api", openAPI.getInfo().getTitle());
        assertEquals("5.0.2", openAPI.getInfo().getVersion());
        assertNotNull(openAPI.getInfo().getDescription());
        assertNotNull(openAPI.getInfo().getLicense());
        assertEquals("Apache-2.0", openAPI.getInfo().getLicense().getName());

        assertNotNull(openAPI.getComponents());
        assertNotNull(openAPI.getComponents().getSecuritySchemes());
        SecurityScheme scheme = openAPI.getComponents().getSecuritySchemes().get(OpenApiConfig.ACCESS_TOKEN_SCHEME);
        assertNotNull(scheme);
        assertEquals(SecurityScheme.Type.APIKEY, scheme.getType());
        assertEquals(SecurityScheme.In.HEADER, scheme.getIn());
        assertEquals(SecurityEnum.HEADER_TOKEN.getValue(), scheme.getName());

        assertNotNull(openAPI.getSecurity());
        assertTrue(openAPI.getSecurity().stream()
                .anyMatch(req -> req.containsKey(OpenApiConfig.ACCESS_TOKEN_SCHEME)));
    }

    /**
     * 验证显式配置 spring.application.version 优先于 BuildProperties，二者均缺失时兜底为 dev。
     */
    @Test
    @SuppressWarnings("unchecked")
    void openApiVersionPrecedenceAndFallback() {
        Properties props = new Properties();
        props.setProperty("version", "5.0.2");
        ObjectProvider<BuildProperties> withBuildInfo = mock(ObjectProvider.class);
        when(withBuildInfo.getIfAvailable()).thenReturn(new BuildProperties(props));

        ObjectProvider<BuildProperties> emptyProvider = mock(ObjectProvider.class);
        when(emptyProvider.getIfAvailable()).thenReturn(null);

        OpenApiConfig config = new OpenApiConfig();
        assertEquals("5.1.0-rc1", config.openAPI("admin-api", "5.1.0-rc1", withBuildInfo).getInfo().getVersion());
        assertEquals(OpenApiConfig.FALLBACK_VERSION, config.openAPI("admin-api", "", emptyProvider).getInfo().getVersion());
    }
}
