package cn.lili.common.security.token;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.properties.JWTTokenProperties;
import cn.lili.common.utils.SpringContextUtil;
import io.jsonwebtoken.io.Decoders;
import io.jsonwebtoken.security.Keys;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

import javax.crypto.SecretKey;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.Objects;

/**
 * JWT 签名与验签密钥工具类。
 * <p>
 * 使用不可变缓存快照避免多线程切换密钥时的读撕裂；生产环境启动前应通过 {@link #validateProductionSecret(String)}
 * 强制校验密钥已覆盖默认值且满足 256 位最低强度要求。
 *
 * @author Chopper
 * @version v1.0
 * 2020-11-18 17:30
 */
@Slf4j
@Component
public class SecretKeyUtil {

    /** HS256 推荐最小密钥字节长度（256 位 = 32 字节） */
    public static final int MIN_SECRET_BYTES = 32;

    /** 静态持有的 JWT 令牌配置属性 */
    private static volatile JWTTokenProperties jwtTokenProperties;

    /** 原子发布的密钥缓存快照，避免 lastSecret 与 cachedKey 独立更新导致竞态 */
    private static volatile CachedSecretKey cachedSecretKey;

    /**
     * 通过构造器注入 JWT 令牌配置属性，供静态签名方法读取。
     *
     * @param properties JWT 令牌配置属性
     */
    public SecretKeyUtil(JWTTokenProperties properties) {
        SecretKeyUtil.jwtTokenProperties = properties;
    }

    /**
     * 手动刷新静态持有的 JWT 令牌配置属性（便于测试环境切换配置）。
     *
     * @param properties JWT 令牌配置属性
     */
    public void setJwtTokenProperties(JWTTokenProperties properties) {
        SecretKeyUtil.jwtTokenProperties = properties;
    }

    /**
     * 构建或获取默认配置的 SecretKey
     *
     * @return 签名密钥
     */
    public static SecretKey generalKey() {
        return generalKeyByDecoders();
    }

    /**
     * 根据当前配置构建 SecretKey
     *
     * @return 签名密钥
     */
    public static SecretKey generalKeyByDecoders() {
        return generalKey(getSecret());
    }

    /**
     * 根据指定的密钥字符串生成 SecretKey，支持原子快照缓存提升高频验签性能
     *
     * @param secret 密钥明文或 Base64 字符串
     * @return 签名密钥
     */
    public static SecretKey generalKey(String secret) {
        if (CharSequenceUtil.isBlank(secret)) {
            secret = JWTTokenProperties.DEFAULT_SECRET;
        }
        CachedSecretKey snapshot = cachedSecretKey;
        if (snapshot != null && Objects.equals(secret, snapshot.secret())) {
            return snapshot.key();
        }
        SecretKey newKey = buildKey(secret);
        cachedSecretKey = new CachedSecretKey(secret, newKey);
        return newKey;
    }

    /**
     * 校验生产环境 JWT 签名密钥强度。
     * <p>
     * 规则：禁止为空、禁止使用仓库公开的 {@link JWTTokenProperties#DEFAULT_SECRET}，
     * 且有效密钥材料长度不得低于 32 字节（256 位）。
     *
     * @param secret 待校验密钥字符串
     * @throws IllegalStateException 密钥不符合生产安全要求时抛出
     */
    public static void validateProductionSecret(String secret) {
        if (CharSequenceUtil.isBlank(secret)) {
            throw new IllegalStateException(
                    "生产环境必须通过环境变量 LILI_JWT_SECRET 或配置项 lili.jwt-setting.secret 提供强随机 JWT 密钥（不少于 32 字节）");
        }
        String trimmed = secret.trim();
        if (JWTTokenProperties.DEFAULT_SECRET.equals(trimmed)) {
            throw new IllegalStateException(
                    "生产环境禁止使用公开默认 JWT 密钥，请通过环境变量 LILI_JWT_SECRET 配置独立的 256 位随机密钥");
        }
        int effectiveLength = measureEffectiveSecretBytes(trimmed);
        if (effectiveLength < MIN_SECRET_BYTES) {
            throw new IllegalStateException(
                    "生产环境 JWT 密钥强度不足（当前仅 " + effectiveLength + " 字节，至少需要 " + MIN_SECRET_BYTES + " 字节 / 256 位）");
        }
    }

    /**
     * 获取当前系统配置的签名密钥
     *
     * @return 密钥字符串
     */
    private static String getSecret() {
        if (jwtTokenProperties != null && CharSequenceUtil.isNotBlank(jwtTokenProperties.getSecret())) {
            return jwtTokenProperties.getSecret();
        }
        try {
            if (SpringContextUtil.getApplicationContext() != null) {
                JWTTokenProperties properties = SpringContextUtil.getBean(JWTTokenProperties.class);
                if (properties != null && CharSequenceUtil.isNotBlank(properties.getSecret())) {
                    return properties.getSecret();
                }
            }
        } catch (Exception e) {
            log.debug("从 Spring 上下文读取 JWT 密钥配置失败，使用默认密钥", e);
        }
        return JWTTokenProperties.DEFAULT_SECRET;
    }

    /**
     * 估算密钥的有效字节长度：若可按 Base64 解码且非空则取解码后字节数，否则取 UTF-8 字节数
     *
     * @param secret 去首尾空白后的密钥字符串
     * @return 有效字节数
     */
    private static int measureEffectiveSecretBytes(String secret) {
        try {
            byte[] decoded = Decoders.BASE64.decode(secret);
            if (decoded.length > 0) {
                return decoded.length;
            }
        } catch (RuntimeException ignored) {
            // 非 Base64 明文密钥（如 JJWT 抛出 DecodingException）按 UTF-8 字节长度计算
        }
        return secret.getBytes(StandardCharsets.UTF_8).length;
    }

    /**
     * 内部构建 SecretKey 实例（优先 Base64 解码，不足 256 位时采用 SHA-256 派生）
     *
     * @param secret 密钥字符串
     * @return 签名密钥
     */
    private static SecretKey buildKey(String secret) {
        byte[] keyBytes;
        try {
            keyBytes = Decoders.BASE64.decode(secret);
            if (keyBytes.length < MIN_SECRET_BYTES) {
                keyBytes = deriveKey256(secret);
            }
        } catch (Exception e) {
            keyBytes = deriveKey256(secret);
        }
        return Keys.hmacShaKeyFor(keyBytes);
    }

    /**
     * 使用 SHA-256 将任意长度密钥派生为 256 位密钥字节数组
     *
     * @param secret 原始密钥字符串
     * @return 32 字节密钥数组
     */
    private static byte[] deriveKey256(String secret) {
        try {
            return MessageDigest.getInstance("SHA-256").digest(secret.getBytes(StandardCharsets.UTF_8));
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException("当前 JVM 不支持 SHA-256 算法", e);
        }
    }

    /**
     * 不可变密钥缓存快照，保证密钥原文与派生对象成对原子发布。
     *
     * @param secret 密钥原文
     * @param key    派生后的 HMAC SecretKey
     * @author Bulbasaur
     * @since 2026-12-06
     */
    private record CachedSecretKey(String secret, SecretKey key) {
    }
}
