package cn.lili.common.security.context;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.SecurityEnum;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.security.token.SecretKeyUtil;
import cn.lili.common.utils.SpringContextUtil;
import cn.lili.common.utils.StringUtils;
import cn.lili.common.utils.JsonUtil;
import io.jsonwebtoken.Claims;
import io.jsonwebtoken.Jwts;
import jakarta.servlet.http.HttpServletRequest;
import lombok.extern.slf4j.Slf4j;
import org.springframework.security.core.Authentication;
import org.springframework.security.core.context.SecurityContextHolder;
import org.springframework.web.context.request.RequestContextHolder;
import org.springframework.web.context.request.ServletRequestAttributes;

/**
 * 用户上下文
 *
 * @author Chopper
 * @version v4.0
 * @since 2020/11/14 20:27
 */
@Slf4j
public class UserContext {

    /**
     * 根据request获取用户信息（已校验服务端会话有效性）
     *
     * @return 授权用户；未登录或会话已失效时返回 null
     */
    public static AuthUser getCurrentUser() {
        // 1. 优先尝试从 Spring Security 上下文获取（已由 Filter 完成 Redis 会话强校验）
        if (SecurityContextHolder.getContext() != null) {
            Authentication authentication = SecurityContextHolder.getContext().getAuthentication();
            if (authentication != null) {
                if (authentication.getDetails() instanceof AuthUser authUser) {
                    return authUser;
                }
                if (authentication.getPrincipal() instanceof AuthUser authUser) {
                    return authUser;
                }
            }
        }
        // 2. 若未经过过滤器（如白名单免登录接口），从请求头解析并强制校验 Redis 存活态
        if (RequestContextHolder.getRequestAttributes() != null) {
            HttpServletRequest request = ((ServletRequestAttributes) RequestContextHolder.getRequestAttributes()).getRequest();
            String accessToken = request.getHeader(SecurityEnum.HEADER_TOKEN.getValue());
            if (StringUtils.isNotEmpty(accessToken)) {
                return getAuthUserWithCache(accessToken);
            }
        }
        return null;
    }

    /**
     * 获取必须登录的当前用户，复用服务端会话校验；需要匿名访问的接口仍使用getCurrentUser。
     *
     * @return 已登录用户
     * @throws ServiceException 未登录或会话已失效时返回USER_NOT_LOGIN业务错误
     */
    public static AuthUser requireCurrentUser() {
        AuthUser user = getCurrentUser();
        if (user == null) {
            throw new ServiceException(ResultCode.USER_NOT_LOGIN);
        }
        return user;
    }

    /**
     * 从已校验的服务端会话获取当前用户ID，不能使用客户端传入的ID替代数据归属。
     * 该方法适用于会员、商家和管理员，角色及店铺权限仍由业务入口校验。
     *
     * @return 当前登录用户ID
     * @throws ServiceException 未登录或会话已失效时返回USER_NOT_LOGIN业务错误
     */
    public static String requireCurrentUserId() {
        return requireCurrentUser().getId();
    }

    /**
     * 从已校验的服务端会话获取当前用户所属店铺ID，角色及店铺权限仍由业务入口校验。
     *
     * @return 当前用户所属店铺ID，未关联店铺时可能为null
     * @throws ServiceException 未登录或会话已失效时抛出USER_NOT_LOGIN业务异常
     */
    public static String requireCurrentStoreId() {
        return requireCurrentUser().getStoreId();
    }

    /**
     * 从已校验的服务端会话获取非空店铺ID；未登录或未关联有效店铺时直接拒绝访问。
     *
     * @return 非空店铺ID
     * @throws ServiceException 未登录或店铺ID为空/空白时抛出USER_AUTHORITY_ERROR业务异常
     */
    public static String requireNonBlankStoreId() {
        AuthUser user = getCurrentUser();
        if (user == null || StringUtils.isBlank(user.getStoreId())) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        return user.getStoreId();
    }

    /**
     * 从已校验的服务端会话获取当前店铺登录用户；未登录或非店铺身份时抛出店铺未登录异常。
     *
     * @return 当前店铺登录用户
     * @throws ServiceException 未登录或角色非店铺时抛出STORE_NOT_LOGIN_ERROR业务异常
     */
    public static AuthUser requireStoreUser() {
        AuthUser currentUser = getCurrentUser();
        if (currentUser == null || !UserEnums.STORE.equals(currentUser.getRole())) {
            throw new ServiceException(ResultCode.STORE_NOT_LOGIN_ERROR);
        }
        return currentUser;
    }

    /**
     * 根据request获取用户信息
     *
     * @return 授权用户
     */
    public static String getUuid() {
        if (RequestContextHolder.getRequestAttributes() != null) {
            HttpServletRequest request = ((ServletRequestAttributes) RequestContextHolder.getRequestAttributes()).getRequest();
            return request.getHeader(SecurityEnum.UUID.getValue());
        }
        return null;
    }


    /**
     * 根据jwt获取token重的用户信息
     *
     * @param cache       缓存
     * @param accessToken token
     * @return 授权用户
     */
    public static AuthUser getAuthUser(Cache cache, String accessToken) {
        try {
            AuthUser authUser = getAuthUser(accessToken);
            assert authUser != null;

            if (!cache.hasKey(CachePrefix.ACCESS_TOKEN.getPrefix(authUser.getRole(), authUser.getId()) + accessToken)) {
                throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
            }
            return authUser;
        } catch (Exception e) {
            return null;
        }
    }

    public static String getCurrentUserToken() {
        if (RequestContextHolder.getRequestAttributes() != null) {
            HttpServletRequest request = ((ServletRequestAttributes) RequestContextHolder.getRequestAttributes()).getRequest();
            return request.getHeader(SecurityEnum.HEADER_TOKEN.getValue());
        }
        return null;
    }

    /**
     * 根据jwt获取token重的用户信息
     *
     * @param accessToken token
     * @return 授权用户
     */
    public static AuthUser getAuthUser(String accessToken) {
        try {
            //获取token的信息
            Claims claims =
                    Jwts.parser()
                            .verifyWith(SecretKeyUtil.generalKeyByDecoders())
                            .build()
                            .parseSignedClaims(accessToken)
                            .getPayload();
            //获取存储在claims中的用户信息
            String json = claims.get(SecurityEnum.USER_CONTEXT.getValue()).toString();
            return JsonUtil.fromJson(json, AuthUser.class);
        } catch (Exception e) {
            return null;
        }
    }

    /**
     * 写入邀请人信息
     */
    public static void settingInviter(String memberId, Cache cache) {
        if (RequestContextHolder.getRequestAttributes() != null) {
            HttpServletRequest request = ((ServletRequestAttributes) RequestContextHolder.getRequestAttributes()).getRequest();
            //邀请人id
            String inviterId = request.getHeader(SecurityEnum.INVITER.getValue());
            if (StringUtils.isNotEmpty(inviterId)) {
                cache.put(CachePrefix.INVITER.getPrefix() + memberId, inviterId);
            }
        }
    }

    /**
     * 根据访问令牌解析用户并校验 Redis 服务端会话存活态（Fail-Closed：容器未就绪、缓存不可用或 Redis 异常时一律拒绝放行）。
     *
     * @param accessToken 访问令牌
     * @return 授权用户；若令牌非法、过期、在 Redis 中已被注销或无法验证服务端会话态，则返回 null
     */
    private static AuthUser getAuthUserWithCache(String accessToken) {
        AuthUser authUser = getAuthUser(accessToken);
        if (authUser == null || authUser.getRole() == null || StringUtils.isBlank(authUser.getId())) {
            return null;
        }
        try {
            if (SpringContextUtil.getApplicationContext() == null) {
                return null;
            }
            Cache cache = SpringContextUtil.getBean(Cache.class);
            if (cache == null) {
                return null;
            }
            if (!cache.hasKey(CachePrefix.ACCESS_TOKEN.getPrefix(authUser.getRole(), authUser.getId()) + accessToken)) {
                return null;
            }
            return authUser;
        } catch (Exception e) {
            log.warn("校验 Redis 会话存活态异常，按 Fail-Closed 策略拒绝访问", e);
            return null;
        }
    }

}
