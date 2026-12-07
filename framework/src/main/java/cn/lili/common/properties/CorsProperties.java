package cn.lili.common.properties;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import org.springframework.boot.context.properties.ConfigurationProperties;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * 跨域（CORS）配置属性。
 * <p>
 * 全端统一采用请求头 {@code accessToken} 鉴权，不依赖浏览器 Cookie 凭据，
 * 因此默认放行跨域来源（{@code *}）并关闭 {@code allowCredentials=false}，避免高危的「任意 Origin 反射 + 凭证」组合，
 * 同时确保客户在本地、公网 IP 或多域名部署时开箱即用；
 * 有安全审计或等保要求的生产环境可通过 {@code lili.security.cors.allowed-origin-patterns} 显式收敛为具体业务域名白名单。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Data
@ConfigurationProperties(prefix = "lili.security.cors")
public class CorsProperties {

    @Schema(description = "允许跨域的来源模式白名单，默认放行 *（搭配 allowCredentials=false），生产环境可按需收敛为具体域名")
    private List<String> allowedOriginPatterns = new ArrayList<>(List.of("*"));

    @Schema(description = "允许的 HTTP 请求方法列表")
    private List<String> allowedMethods = new ArrayList<>(Arrays.asList(
            "GET", "POST", "PUT", "DELETE", "PATCH", "OPTIONS"
    ));

    @Schema(description = "允许的请求头列表")
    private List<String> allowedHeaders = new ArrayList<>(List.of("*"));

    @Schema(description = "是否允许携带 Cookie / 浏览器凭据，默认关闭；仅在配置明确域名白名单且确需 Cookie 跨域时开启")
    private boolean allowCredentials = false;

    @Schema(description = "预检请求（OPTIONS）缓存时长，单位秒")
    private long maxAge = 3600L;
}
