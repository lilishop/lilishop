package cn.lili.common.security.config;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.properties.JWTTokenProperties;
import cn.lili.common.security.token.SecretKeyUtil;
import lombok.RequiredArgsConstructor;
import org.springframework.beans.factory.InitializingBean;
import org.springframework.core.env.Environment;
import org.springframework.core.env.Profiles;
import org.springframework.stereotype.Component;

import java.util.Set;

/**
 * 生产环境启动安全卫士（Fail-Closed）。
 * <p>
 * 仅在激活 {@code prod} Profile 时生效，用于在服务对外提供流量前拦截以下高危默认弱凭证：
 * <ul>
 *     <li>未覆盖公开默认密钥或长度不足 256 位的 {@code lili.jwt-setting.secret}（{@code LILI_JWT_SECRET}）</li>
 *     <li>为空或仍使用公开弱密码（{@code lilishop}）的数据库密码（{@code spring.datasource.password}）</li>
 *     <li>仍使用公开弱密码（{@code lilishop}）的 Redis 密码（{@code spring.data.redis.password}）</li>
 *     <li>仍使用公开弱口令（{@code lili}）的 Jasypt 加密口令（{@code jasypt.encryptor.password}）</li>
 * </ul>
 * 开发与测试 Profile 不受此限制，保障本地开箱即用。
 *
 * @author Bulbasaur
 * @since 2026-12-06
 */
@Component
@RequiredArgsConstructor
public class ProductionSecurityGuard implements InitializingBean {

    /** 生产 Profile 名称 */
    private static final Profiles PROD_PROFILE = Profiles.of("prod");

    /** 历史上公开在仓库中的默认弱密码集合，生产环境严禁继续使用 */
    private static final Set<String> FORBIDDEN_DB_AND_REDIS_PASSWORDS = Set.of("lilishop", "123456", "root");

    /** 历史上公开在仓库中的默认 Jasypt 口令 */
    private static final String FORBIDDEN_JASYPT_PASSWORD = "lili";

    /** Spring 运行环境 */
    private final Environment environment;

    /** JWT 令牌配置 */
    private final JWTTokenProperties jwtTokenProperties;

    @Override
    public void afterPropertiesSet() {
        validateIfProduction();
    }

    /**
     * 若当前处于 {@code prod} 环境则执行生产安全配置强校验；非生产环境直接放行。
     *
     * @throws IllegalStateException 检测到缺失或公开默认弱密钥/弱密码时抛出
     */
    public void validateIfProduction() {
        if (!environment.acceptsProfiles(PROD_PROFILE)) {
            return;
        }
        SecretKeyUtil.validateProductionSecret(jwtTokenProperties.getSecret());
        validateDatasourcePassword();
        validateRedisPassword();
        validateJasyptPassword();
    }

    /**
     * 校验生产环境数据库密码不得为空或沿用仓库默认弱密码
     */
    private void validateDatasourcePassword() {
        String dbPassword = environment.getProperty("spring.datasource.password");
        if (CharSequenceUtil.isBlank(dbPassword)
                || FORBIDDEN_DB_AND_REDIS_PASSWORDS.contains(dbPassword.trim())) {
            throw new IllegalStateException(
                    "生产环境必须通过环境变量 LILI_DB_PASSWORD 配置独立数据库强密码，禁止留空或使用公开默认密码");
        }
    }

    /**
     * 校验生产环境 Redis 密码不得沿用仓库默认弱密码
     */
    private void validateRedisPassword() {
        String redisPassword = environment.getProperty("spring.data.redis.password");
        if (CharSequenceUtil.isNotBlank(redisPassword)
                && FORBIDDEN_DB_AND_REDIS_PASSWORDS.contains(redisPassword.trim())) {
            throw new IllegalStateException(
                    "生产环境禁止使用公开默认 Redis 密码，请通过环境变量 LILI_REDIS_PASSWORD 配置强密码");
        }
    }

    /**
     * 校验生产环境 Jasypt 口令不得沿用仓库默认弱口令
     */
    private void validateJasyptPassword() {
        String jasyptPassword = environment.getProperty("jasypt.encryptor.password");
        if (CharSequenceUtil.isNotBlank(jasyptPassword)
                && FORBIDDEN_JASYPT_PASSWORD.equals(jasyptPassword.trim())) {
            throw new IllegalStateException(
                    "生产环境禁止使用公开默认 Jasypt 口令，请通过环境变量 JASYPT_ENCRYPTOR_PASSWORD 覆盖");
        }
    }
}
