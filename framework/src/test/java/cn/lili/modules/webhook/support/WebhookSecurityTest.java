package cn.lili.modules.webhook.support;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.webhook.config.WebhookProperties;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.net.InetAddress;
import java.net.URI;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Webhook HMAC-SHA256 签名工具与防 SSRF 校验器单元测试。
 * 覆盖签名验签、篡改拦截、密钥脱敏及各类内网/回环/云元数据/CGNAT/ULA 地址阻断。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class WebhookSecurityTest {

    /**
     * 验证 HMAC-SHA256 签名可正常验签，且载荷、时间戳或密钥任意篡改均验签失败。
     */
    @Test
    void signerShouldSignVerifyAndDetectTampering() {
        String secret = WebhookSigner.generateSecret();
        assertTrue(secret.startsWith("whsec_"));
        assertTrue(secret.length() >= 32);
        assertEquals("****" + secret.substring(secret.length() - 4), WebhookSigner.maskSecret(secret));

        String timestamp = "1764936000";
        String payload = "{\"eventType\":\"order.paid\",\"businessKey\":\"O1001\"}";
        String signature = WebhookSigner.sign(secret, timestamp, payload);

        assertTrue(signature.startsWith(WebhookSigner.SIGNATURE_PREFIX));
        assertTrue(WebhookSigner.verify(secret, timestamp, payload, signature));
        assertFalse(WebhookSigner.verify(secret, "1764936001", payload, signature));
        assertFalse(WebhookSigner.verify(secret, timestamp, payload + " ", signature));
        assertFalse(WebhookSigner.verify("wrong-secret", timestamp, payload, signature));
    }

    /**
     * 验证默认配置允许公网 HTTPS/HTTP 地址通过校验。
     */
    @Test
    void validatorShouldAllowPublicHttpAndHttpsTargets() throws Exception {
        WebhookProperties props = new WebhookProperties();
        WebhookUrlValidator validator = WebhookUrlValidator.forTest(
                props,
                host -> new InetAddress[]{InetAddress.getByName("93.184.216.34")}
        );

        URI uri = validator.validate("https://hooks.partner.example.com/lilishop");
        assertEquals("https", uri.getScheme());
        assertEquals("hooks.partner.example.com", uri.getHost());
    }

    /**
     * 验证默认配置拒绝非 http/https 协议及内嵌认证凭据的 URL。
     */
    @ParameterizedTest
    @ValueSource(strings = {
            "file:///etc/passwd",
            "ftp://example.com/hook",
            "gopher://127.0.0.1:6379/_INFO",
            "https://user:pass@hooks.example.com/cb"
    })
    void validatorShouldRejectUnsafeSchemesAndEmbeddedCredentials(String unsafeUrl) {
        WebhookProperties props = new WebhookProperties();
        WebhookUrlValidator validator = WebhookUrlValidator.forTest(
                props,
                host -> new InetAddress[]{InetAddress.getByName("93.184.216.34")}
        );

        assertThrows(ServiceException.class, () -> validator.validate(unsafeUrl));
    }

    /**
     * 验证默认防 SSRF 策略阻断回环、RFC1918 内网、云元数据、CGNAT 及 IPv6 ULA 地址。
     */
    @ParameterizedTest
    @ValueSource(strings = {
            "127.0.0.1",
            "10.0.0.8",
            "172.16.0.10",
            "192.168.31.100",
            "169.254.169.254",
            "100.64.0.1",
            "0.0.0.0",
            "::1",
            "fc00::1",
            "fe80::1"
    })
    void validatorShouldBlockPrivateLoopbackAndMetadataAddresses(String disallowedIp) {
        WebhookProperties props = new WebhookProperties();
        WebhookUrlValidator validator = WebhookUrlValidator.forTest(
                props,
                host -> new InetAddress[]{InetAddress.getByName(disallowedIp)}
        );

        assertThrows(ServiceException.class, () -> validator.validate("https://evil.example.com/hook"));
    }

    /**
     * 验证双解析记录只要包含任一内网 IP 仍整体拒绝，仅当显式开启 allowPrivateAddresses 才放行。
     */
    @Test
    void validatorShouldRejectMixedDnsResponsesUnlessExplicitlyAllowed() {
        WebhookProperties props = new WebhookProperties();
        WebhookUrlValidator strictValidator = WebhookUrlValidator.forTest(
                props,
                host -> new InetAddress[]{
                        InetAddress.getByName("93.184.216.34"),
                        InetAddress.getByName("169.254.169.254")
                }
        );
        assertThrows(ServiceException.class, () -> strictValidator.validate("https://rebind.example.com/cb"));

        props.setAllowPrivateAddresses(true);
        WebhookUrlValidator devValidator = WebhookUrlValidator.forTest(
                props,
                host -> new InetAddress[]{InetAddress.getByName("127.0.0.1")}
        );
        assertEquals("http://127.0.0.1:9999/cb", devValidator.validate("http://127.0.0.1:9999/cb").toString());
    }
}
