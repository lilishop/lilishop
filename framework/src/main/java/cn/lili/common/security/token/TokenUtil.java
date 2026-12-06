package cn.lili.common.security.token;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.JWTTokenProperties;
import cn.lili.common.utils.SpringContextUtil;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.SecuritySetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.SecurityEnum;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.utils.JsonUtil;
import io.jsonwebtoken.*;
import io.jsonwebtoken.security.SignatureException;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

import java.util.Date;
import java.util.UUID;
import java.util.concurrent.TimeUnit;

/**
 * JWT 访问令牌与刷新令牌签发、续期与轮换工具类。
 * 买家端默认 AccessToken 24 小时 / RefreshToken 30 天；管理端、商家端及客服端默认 AccessToken 2 小时 / RefreshToken 7 天，
 * 均支持通过 SECURITY_SETTING 动态覆写，且每次签发附带唯一 jti 并在刷新时立即作废旧 RefreshToken 防止重放。
 *
 * @author Chopper
 * @version v1.0
 * 2020-11-12 18:44
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class TokenUtil {

    /** 买家端默认刷新令牌有效期（30 天，单位：分钟） */
    private static final long DEFAULT_BUYER_REFRESH_MINUTES = 30 * 24 * 60L;
    /** 管理端/商家端/客服端默认刷新令牌有效期（7 天，单位：分钟） */
    private static final long DEFAULT_MANAGER_REFRESH_MINUTES = 7 * 24 * 60L;

    /** JWT 令牌配置属性 */
    private final JWTTokenProperties tokenProperties;
    /** 缓存服务 */
    private final Cache cache;

    /**
     * 构建访问令牌与刷新令牌并写入 Redis 有效会话集合。
     *
     * @param authUser 授权主体信息
     * @return 新签发的双令牌对象
     */
    public Token createToken(AuthUser authUser) {
        Token token = new Token();
        Long tokenExpireTime = getAccessTokenExpireTime(authUser);
        String accessToken = createToken(authUser, tokenExpireTime);

        cache.put(CachePrefix.ACCESS_TOKEN.getPrefix(authUser.getRole(), authUser.getId()) + accessToken, 1,
                tokenExpireTime, TimeUnit.MINUTES);

        Long expireTime = getRefreshTokenExpireTime(authUser, tokenExpireTime);
        String refreshToken = createToken(authUser, expireTime);
        cache.put(CachePrefix.REFRESH_TOKEN.getPrefix(authUser.getRole(), authUser.getId()) + refreshToken, 1,
                expireTime, TimeUnit.MINUTES);

        token.setAccessToken(accessToken);
        token.setRefreshToken(refreshToken);
        return token;
    }

    /**
     * 校验并单次轮换刷新令牌：先校验并立即作废旧 RefreshToken，再签发带新 jti 的双令牌，避免同秒续期键冲突与旧令牌重放。
     *
     * @param oldRefreshToken 旧刷新令牌
     * @return 新签发的双令牌对象
     */
    public Token refreshToken(String oldRefreshToken) {
        if (CharSequenceUtil.isBlank(oldRefreshToken)) {
            throw new ServiceException(ResultCode.USER_AUTH_EXPIRED);
        }

        Claims claims;
        try {
            claims = Jwts.parser()
                    .verifyWith(SecretKeyUtil.generalKeyByDecoders())
                    .build()
                    .parseSignedClaims(oldRefreshToken)
                    .getPayload();
        } catch (ExpiredJwtException | UnsupportedJwtException | MalformedJwtException | SignatureException |
                 IllegalArgumentException e) {
            throw new ServiceException(ResultCode.USER_AUTH_EXPIRED);
        }

        String json = claims.get(SecurityEnum.USER_CONTEXT.getValue()).toString();
        AuthUser authUser = JsonUtil.fromJson(json, AuthUser.class);
        UserEnums userEnums = authUser.getRole();
        boolean longTerm = Boolean.TRUE.equals(authUser.getLongTerm());

        String oldRefreshKey = CachePrefix.REFRESH_TOKEN.getPrefix(userEnums, authUser.getId()) + oldRefreshToken;
        if (cache.hasKey(oldRefreshKey)) {
            // 先作废旧刷新令牌再签发新令牌，防止重放与同秒签发覆盖
            cache.remove(oldRefreshKey);

            Token token = new Token();
            Long tokenExpireTime = getAccessTokenExpireTime(authUser);
            String accessToken = createToken(authUser, tokenExpireTime);
            cache.put(CachePrefix.ACCESS_TOKEN.getPrefix(userEnums, authUser.getId()) + accessToken, 1,
                    tokenExpireTime, TimeUnit.MINUTES);

            if (longTerm) {
                authUser.setLongTerm(true);
            }
            Long expirationTime = getRefreshTokenExpireTime(authUser, tokenExpireTime);
            String refreshToken = createToken(authUser, expirationTime);
            cache.put(CachePrefix.REFRESH_TOKEN.getPrefix(userEnums, authUser.getId()) + refreshToken, 1,
                    expirationTime, TimeUnit.MINUTES);

            token.setAccessToken(accessToken);
            token.setRefreshToken(refreshToken);
            return token;
        } else {
            throw new ServiceException(ResultCode.USER_AUTH_EXPIRED);
        }
    }

    /**
     * 读取安全设置中的令牌配置，读取失败或未配置时返回 {@code null} 以回落到 YAML 默认值。
     *
     * @return 安全设置对象或 {@code null}
     */
    private SecuritySetting loadSecuritySetting() {
        try {
            SettingService settingService = SpringContextUtil.getBean(SettingService.class);
            if (settingService != null) {
                Setting setting = settingService.get(SettingEnum.SECURITY_SETTING.name());
                if (setting != null && CharSequenceUtil.isNotBlank(setting.getSettingValue())) {
                    return JSONUtil.toBean(setting.getSettingValue(), SecuritySetting.class);
                }
            }
        } catch (Exception e) {
            log.debug("读取令牌过期时间安全配置失败，回退默认配置", e);
        }
        return null;
    }

    /**
     * 解析当前角色的访问令牌有效期（单位：分钟）。
     *
     * @param authUser 授权主体信息
     * @return 访问令牌有效期（分钟，保证大于 0）
     */
    private Long getAccessTokenExpireTime(AuthUser authUser) {
        if (authUser != null) {
            SecuritySetting securitySetting = loadSecuritySetting();
            if (securitySetting != null) {
                if (UserEnums.MEMBER.equals(authUser.getRole())) {
                    if (securitySetting.getBuyerTokenExpireTime() != null && securitySetting.getBuyerTokenExpireTime() > 0) {
                        return securitySetting.getBuyerTokenExpireTime();
                    }
                } else {
                    if (securitySetting.getManagerTokenExpireTime() != null && securitySetting.getManagerTokenExpireTime() > 0) {
                        return securitySetting.getManagerTokenExpireTime();
                    }
                }
            }
        }
        if (tokenProperties != null && tokenProperties.getTokenExpireTime() > 0) {
            return tokenProperties.getTokenExpireTime();
        }
        return 60L;
    }

    /**
     * 获取刷新令牌（RefreshToken）过期时间（单位：分钟），并保证不短于对应的 AccessToken 有效期。
     * 买家端默认 30 天（43200 分钟），管理端/商家端/客服端默认 7 天（10080 分钟），均支持 SECURITY_SETTING 动态配置。
     *
     * @param authUser        授权用户
     * @param tokenExpireTime 当前访问令牌过期时间（分钟）
     * @return 刷新令牌过期时间（分钟）
     */
    private Long getRefreshTokenExpireTime(AuthUser authUser, Long tokenExpireTime) {
        long accessMinutes = tokenExpireTime != null && tokenExpireTime > 0 ? tokenExpireTime : 60L;
        if (authUser != null) {
            SecuritySetting securitySetting = loadSecuritySetting();
            if (UserEnums.MEMBER.equals(authUser.getRole())) {
                if (securitySetting != null
                        && securitySetting.getBuyerRefreshTokenExpireTime() != null
                        && securitySetting.getBuyerRefreshTokenExpireTime() > 0) {
                    return Math.max(securitySetting.getBuyerRefreshTokenExpireTime(), accessMinutes);
                }
                long configured = tokenProperties != null && tokenProperties.getRefreshTokenExpireTime() > 0
                        ? tokenProperties.getRefreshTokenExpireTime()
                        : DEFAULT_BUYER_REFRESH_MINUTES;
                return Math.max(configured, accessMinutes);
            }
            if (securitySetting != null
                    && securitySetting.getManagerRefreshTokenExpireTime() != null
                    && securitySetting.getManagerRefreshTokenExpireTime() > 0) {
                return Math.max(securitySetting.getManagerRefreshTokenExpireTime(), accessMinutes);
            }
            if (Boolean.TRUE.equals(authUser.getLongTerm())
                    && tokenProperties != null
                    && tokenProperties.getRefreshTokenExpireTime() > 0) {
                return Math.max(tokenProperties.getRefreshTokenExpireTime(), accessMinutes);
            }
            long managerRefresh = tokenProperties != null && tokenProperties.getManagerRefreshTokenExpireTime() > 0
                    ? tokenProperties.getManagerRefreshTokenExpireTime()
                    : DEFAULT_MANAGER_REFRESH_MINUTES;
            return Math.max(managerRefresh, accessMinutes);
        }
        return Math.max(accessMinutes * 2, 120L);
    }

    /**
     * 生成带唯一 jti 标识的 JWT 令牌字符串。
     *
     * @param authUser       jwt 主体对象
     * @param expirationTime 过期时间（分钟）
     * @return JWT 字符串
     */
    private String createToken(AuthUser authUser, Long expirationTime) {
        return Jwts.builder()
                .id(UUID.randomUUID().toString())
                .claim(SecurityEnum.USER_CONTEXT.getValue(), JsonUtil.toJson(authUser))
                .subject(authUser.getUsername())
                .expiration(new Date(System.currentTimeMillis() + expirationTime * 60 * 1000))
                .signWith(SecretKeyUtil.generalKey())
                .compact();
    }
}
