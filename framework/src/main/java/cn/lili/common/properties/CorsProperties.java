package cn.lili.common.properties;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import org.springframework.boot.context.properties.ConfigurationProperties;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * 跨域（CORS）安全白名单配置属性。
 * <p>
 * 默认仅放行本地开发回环地址（{@code http://localhost:*}、{@code http://127.0.0.1:*}），
 * 生产环境应通过 {@code lili.security.cors.allowed-origin-patterns} 显式配置业务前端域名白名单，
 * 避免在开启 {@code allowCredentials=true} 时使用全放行通配符 {@code *}。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
@ConfigurationProperties(prefix = "lili.security.cors")
public class CorsProperties {

    @Schema(description = "允许跨域的来源模式白名单，默认仅放行本地开发地址，生产环境请配置具体域名")
    private List<String> allowedOriginPatterns = new ArrayList<>(Arrays.asList(
            "http://localhost:*",
            "http://127.0.0.1:*"
    ));

    @Schema(description = "允许的 HTTP 请求方法列表")
    private List<String> allowedMethods = new ArrayList<>(Arrays.asList(
            "GET", "POST", "PUT", "DELETE", "PATCH", "OPTIONS"
    ));

    @Schema(description = "允许的请求头列表")
    private List<String> allowedHeaders = new ArrayList<>(List.of("*"));

    @Schema(description = "是否允许携带 Cookie / Authorization 等凭证")
    private boolean allowCredentials = true;

    @Schema(description = "预检请求（OPTIONS）缓存时长，单位秒")
    private long maxAge = 3600L;
}
