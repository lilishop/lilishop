package cn.lili.modules.webhook.support;

import cn.hutool.core.text.CharSequenceUtil;

import javax.crypto.Mac;
import javax.crypto.spec.SecretKeySpec;
import java.nio.charset.StandardCharsets;
import java.security.GeneralSecurityException;
import java.security.MessageDigest;
import java.security.SecureRandom;
import java.util.HexFormat;

/**
 * Outbound Webhook HMAC-SHA256 签名工具与密钥生成器。
 * <p>
 * 签名规则：对 {@code "{timestamp}.{payload}"} 计算 HMAC-SHA256 摘要，格式化为 {@code sha256=<lowercase-hex>}；
 * 校验时使用 {@link MessageDigest#isEqual(byte[], byte[])} 常量时间比对，防范时序攻击。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public final class WebhookSigner {

    /** 事件类型请求头 */
    public static final String HEADER_EVENT = "X-Lilishop-Event";
    /** 投递记录唯一 ID 请求头（供接收端做幂等去重） */
    public static final String HEADER_DELIVERY_ID = "X-Lilishop-Delivery-Id";
    /** 秒级 Unix 时间戳请求头（供接收端防重放窗口校验） */
    public static final String HEADER_TIMESTAMP = "X-Lilishop-Timestamp";
    /** HMAC-SHA256 签名请求头 */
    public static final String HEADER_SIGNATURE = "X-Lilishop-Signature";
    /** 签名前缀 */
    public static final String SIGNATURE_PREFIX = "sha256=";

    /** HMAC 算法名称 */
    private static final String HMAC_SHA256 = "HmacSHA256";
    /** 安全随机数生成器 */
    private static final SecureRandom SECURE_RANDOM = new SecureRandom();
    /** 十六进制编码器 */
    private static final HexFormat HEX = HexFormat.of();

    private WebhookSigner() {
    }

    /**
     * 为 Webhook 请求载荷生成带前缀的 HMAC-SHA256 签名。
     *
     * @param secret    端点签名密钥
     * @param timestamp 秒级时间戳字符串
     * @param payload   UTF-8 JSON 请求体
     * @return {@code sha256=<hex>} 格式签名
     */
    public static String sign(String secret, String timestamp, String payload) {
        if (CharSequenceUtil.isBlank(secret)) {
            throw new IllegalArgumentException("Webhook 签名密钥不能为空");
        }
        String content = CharSequenceUtil.nullToEmpty(timestamp) + "." + CharSequenceUtil.nullToEmpty(payload);
        try {
            Mac mac = Mac.getInstance(HMAC_SHA256);
            mac.init(new SecretKeySpec(secret.getBytes(StandardCharsets.UTF_8), HMAC_SHA256));
            byte[] digest = mac.doFinal(content.getBytes(StandardCharsets.UTF_8));
            return SIGNATURE_PREFIX + HEX.formatHex(digest);
        } catch (GeneralSecurityException e) {
            throw new IllegalStateException("计算 Webhook HMAC-SHA256 签名失败", e);
        }
    }

    /**
     * 常量时间校验 Webhook 请求签名是否匹配。
     *
     * @param secret          端点签名密钥
     * @param timestamp       请求头中的秒级时间戳
     * @param payload         原始请求体字符串
     * @param signatureHeader 请求头 {@code X-Lilishop-Signature}
     * @return {@code true} 表示签名有效
     */
    public static boolean verify(String secret, String timestamp, String payload, String signatureHeader) {
        if (CharSequenceUtil.isBlank(secret) || CharSequenceUtil.isBlank(signatureHeader)) {
            return false;
        }
        String expected = sign(secret, timestamp, payload);
        return MessageDigest.isEqual(
                expected.getBytes(StandardCharsets.UTF_8),
                signatureHeader.trim().getBytes(StandardCharsets.UTF_8)
        );
    }

    /**
     * 生成高熵默认 Webhook 签名密钥（前缀 {@code whsec_} + 32 字节随机十六进制）。
     *
     * @return 新生成的签名密钥
     */
    public static String generateSecret() {
        byte[] bytes = new byte[24];
        SECURE_RANDOM.nextBytes(bytes);
        return "whsec_" + HEX.formatHex(bytes);
    }

    /**
     * 对 Webhook 密钥执行脱敏处理（仅保留末尾 4 位，防止列表接口泄露明文）。
     *
     * @param secret 原始密钥
     * @return 脱敏密钥
     */
    public static String maskSecret(String secret) {
        if (CharSequenceUtil.isBlank(secret)) {
            return "";
        }
        if (secret.length() <= 4) {
            return "****";
        }
        return "****" + secret.substring(secret.length() - 4);
    }
}
