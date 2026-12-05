package cn.lili.common.security.config;

import cn.lili.common.properties.JWTTokenProperties;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.mock.env.MockEnvironment;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * 生产环境启动安全卫士单元测试，验证非 prod 放行及 prod 下各类弱凭证阻断行为。
 *
 * @author Bulbasaur
 * @since 2026-12-06
 */
class ProductionSecurityGuardTest {

    /** 合法的 32 字节 Base64 生产测试密钥 */
    private static final String STRONG_JWT_SECRET = "MTIzNDU2Nzg5MDEyMzQ1Njc4OTAxMjM0NTY3ODkwMTI=";

    /**
     * 验证非 prod 环境（如 dev）允许沿用默认开发配置以保障开箱即用
     */
    @Test
    @DisplayName("非 prod 环境放行默认开发配置")
    void allowsDefaultsOutsideProd() {
        MockEnvironment env = new MockEnvironment().withProperty("spring.datasource.password", "lilishop");
        env.setActiveProfiles("dev");
        ProductionSecurityGuard guard = new ProductionSecurityGuard(env, new JWTTokenProperties());

        assertDoesNotThrow(guard::afterPropertiesSet);
    }

    /**
     * 验证 prod 环境拦截公开默认 JWT 密钥与留空 JWT 密钥
     */
    @Test
    @DisplayName("prod 环境拒绝默认或空 JWT 密钥")
    void rejectsDefaultOrBlankJwtSecretInProd() {
        MockEnvironment env = buildValidProdEnv();

        ProductionSecurityGuard defaultGuard = new ProductionSecurityGuard(env, new JWTTokenProperties());
        assertThrows(IllegalStateException.class, defaultGuard::afterPropertiesSet);

        JWTTokenProperties blankProps = new JWTTokenProperties();
        blankProps.setSecret("");
        ProductionSecurityGuard blankGuard = new ProductionSecurityGuard(env, blankProps);
        assertThrows(IllegalStateException.class, blankGuard::afterPropertiesSet);
    }

    /**
     * 验证 prod 环境拦截公开弱数据库密码、弱 Redis 密码与弱 Jasypt 口令
     */
    @Test
    @DisplayName("prod 环境拒绝公开默认数据库/Redis/Jasypt 弱密码")
    void rejectsWeakCredentialsInProd() {
        JWTTokenProperties strongJwt = new JWTTokenProperties();
        strongJwt.setSecret(STRONG_JWT_SECRET);

        MockEnvironment weakDbEnv = buildValidProdEnv().withProperty("spring.datasource.password", "lilishop");
        assertThrows(IllegalStateException.class, () -> new ProductionSecurityGuard(weakDbEnv, strongJwt).afterPropertiesSet());

        MockEnvironment blankDbEnv = buildValidProdEnv().withProperty("spring.datasource.password", "");
        assertThrows(IllegalStateException.class, () -> new ProductionSecurityGuard(blankDbEnv, strongJwt).afterPropertiesSet());

        MockEnvironment weakRedisEnv = buildValidProdEnv().withProperty("spring.data.redis.password", "lilishop");
        assertThrows(IllegalStateException.class, () -> new ProductionSecurityGuard(weakRedisEnv, strongJwt).afterPropertiesSet());

        MockEnvironment weakJasyptEnv = buildValidProdEnv().withProperty("jasypt.encryptor.password", "lili");
        assertThrows(IllegalStateException.class, () -> new ProductionSecurityGuard(weakJasyptEnv, strongJwt).afterPropertiesSet());
    }

    /**
     * 验证 prod 环境在全部强凭证配置齐全时顺利通过启动校验
     */
    @Test
    @DisplayName("prod 环境强凭证齐全时正常放行")
    void passesWithStrongProdCredentials() {
        JWTTokenProperties strongJwt = new JWTTokenProperties();
        strongJwt.setSecret(STRONG_JWT_SECRET);
        ProductionSecurityGuard guard = new ProductionSecurityGuard(buildValidProdEnv(), strongJwt);

        assertDoesNotThrow(guard::afterPropertiesSet);
    }

    /**
     * 构造符合生产安全基线的 MockEnvironment
     *
     * @return 已启用 prod 且具备强密码的测试环境
     */
    private MockEnvironment buildValidProdEnv() {
        MockEnvironment env = new MockEnvironment()
                .withProperty("spring.datasource.password", "StrongDbPass#2026!")
                .withProperty("spring.data.redis.password", "StrongRedisPass#2026!")
                .withProperty("jasypt.encryptor.password", "StrongJasyptKey#2026!");
        env.setActiveProfiles("prod");
        return env;
    }
}
