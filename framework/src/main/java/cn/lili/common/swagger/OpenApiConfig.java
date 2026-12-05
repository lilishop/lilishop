package cn.lili.common.swagger;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.security.enums.SecurityEnum;
import io.swagger.v3.oas.models.Components;
import io.swagger.v3.oas.models.OpenAPI;
import io.swagger.v3.oas.models.SpecVersion;
import io.swagger.v3.oas.models.info.Info;
import io.swagger.v3.oas.models.info.License;
import io.swagger.v3.oas.models.security.SecurityRequirement;
import io.swagger.v3.oas.models.security.SecurityScheme;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.info.BuildProperties;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * OpenAPI 3.1 文档基础配置，统一声明接口元信息与 {@code accessToken} 请求头鉴权方案。
 * 文档版本号优先读取显式配置 {@code spring.application.version}，未配置时自动从 Maven
 * {@code spring-boot-maven-plugin:build-info} 生成的 {@link BuildProperties} 读取 {@code pom.xml} 版本，
 * 避免在 Java 代码中硬编码版本号。
 */
@Configuration
public class OpenApiConfig {

    /** OpenAPI 组件中注册的访问令牌鉴权方案名称 */
    public static final String ACCESS_TOKEN_SCHEME = SecurityEnum.HEADER_TOKEN.getValue();

    /** 缺失配置与构建元信息时的兜底版本标识 */
    static final String FALLBACK_VERSION = "dev";

    /**
     * 构建 OpenAPI 3.1 元信息与全局访问令牌鉴权声明。
     *
     * @param appName               应用名称（默认 {@code lilishop}）
     * @param configuredVersion     显式配置的应用版本（可选，留空则自动读取构建元信息）
     * @param buildPropertiesProvider Spring Boot 构建元信息提供器（由 Maven {@code build-info} 自动生成）
     * @return 配置完成的 OpenAPI 模型
     */
    @Bean
    public OpenAPI openAPI(@Value("${spring.application.name:lilishop}") String appName,
                           @Value("${spring.application.version:}") String configuredVersion,
                           ObjectProvider<BuildProperties> buildPropertiesProvider) {
        String resolvedVersion = resolveVersion(configuredVersion,
                buildPropertiesProvider != null ? buildPropertiesProvider.getIfAvailable() : null);

        SecurityScheme accessTokenScheme = new SecurityScheme()
                .type(SecurityScheme.Type.APIKEY)
                .in(SecurityScheme.In.HEADER)
                .name(SecurityEnum.HEADER_TOKEN.getValue())
                .description("登录接口签发的访问令牌，通过 HTTP 请求头 accessToken 传入");

        return new OpenAPI(SpecVersion.V31)
                .info(new Info()
                        .title(appName)
                        .version(resolvedVersion)
                        .description("Lilishop 电商系统 REST API 文档。受保护接口需在请求头携带 accessToken；"
                                + "HTTP 状态码语义：400 业务/参数异常，401 未登录或令牌失效，403 无权访问，500 服务端内部异常。")
                        .license(new License()
                                .name("Apache-2.0")
                                .url("https://www.apache.org/licenses/LICENSE-2.0")))
                .components(new Components().addSecuritySchemes(ACCESS_TOKEN_SCHEME, accessTokenScheme))
                .addSecurityItem(new SecurityRequirement().addList(ACCESS_TOKEN_SCHEME));
    }

    /**
     * 解析 OpenAPI 文档展示版本号：显式配置优先，其次读取 {@link BuildProperties} 中的 Maven 版本，最后回退为 {@code dev}。
     *
     * @param configuredVersion 显式配置的 {@code spring.application.version}
     * @param buildProperties   构建元信息（IDE 未执行 Maven build-info 时可能为空）
     * @return 解析后的展示版本号
     */
    private String resolveVersion(String configuredVersion, BuildProperties buildProperties) {
        if (CharSequenceUtil.isNotBlank(configuredVersion)) {
            return configuredVersion.trim();
        }
        if (buildProperties != null && CharSequenceUtil.isNotBlank(buildProperties.getVersion())) {
            return buildProperties.getVersion().trim();
        }
        return FALLBACK_VERSION;
    }
}
