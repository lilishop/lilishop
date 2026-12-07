package cn.lili.cache.limit.interceptor;

import cn.lili.cache.limit.annotation.LimitPoint;
import cn.lili.cache.limit.enums.LimitTypeEnums;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.IpUtils;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.lang3.StringUtils;
import org.aspectj.lang.JoinPoint;
import org.aspectj.lang.annotation.Aspect;
import org.aspectj.lang.annotation.Before;
import org.aspectj.lang.reflect.MethodSignature;
import org.springframework.aop.support.AopUtils;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.DefaultParameterNameDiscoverer;
import org.springframework.data.redis.core.StringRedisTemplate;
import org.springframework.data.redis.core.script.DefaultRedisScript;
import org.springframework.expression.EvaluationContext;
import org.springframework.expression.Expression;
import org.springframework.expression.spel.standard.SpelExpressionParser;
import org.springframework.expression.spel.support.SimpleEvaluationContext;
import org.springframework.web.context.request.RequestContextHolder;
import org.springframework.web.context.request.ServletRequestAttributes;

import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

/**
 * 流量拦截切面，基于 Redis Lua 固定窗口脚本对标注了 {@link LimitPoint}（支持重复叠加）的接口执行原子计数限流。
 * <p>关键安全与容错边界：
 * <ul>
 *     <li>客户端 IP 来自 {@link IpUtils#getIpAddress}，依赖容器原生 {@code RemoteIpValve} 解析结果，不盲信原始代理头；</li>
 *     <li>{@code keyExpression} 采用只读 {@link SimpleEvaluationContext} 解析，禁止类型引用与任意方法调用；</li>
 *     <li>不再静默吞掉 {@link NullPointerException}，Redis 异常或返回空计数时严格按 {@link LimitPoint#failOpen()} 执行放行或拒绝。</li>
 * </ul>
 *
 * @author Chopper
 */
@Aspect
@Configuration
@Slf4j
@RequiredArgsConstructor
public class LimitInterceptor {

    /** 缺失请求上下文时的兜底客户端标识 */
    private static final String UNKNOWN_IP = "unknown";

    /** SpEL 表达式解析器 */
    private static final SpelExpressionParser SPEL_PARSER = new SpelExpressionParser();

    /** 方法参数名发现器 */
    private static final DefaultParameterNameDiscoverer PARAMETER_NAME_DISCOVERER = new DefaultParameterNameDiscoverer();

    /** 已解析的 SpEL 表达式缓存，避免每次请求重复解析语法树 */
    private static final Map<String, Expression> EXPRESSION_CACHE = new ConcurrentHashMap<>();

    /** 字符串 Redis 模板 */
    private final StringRedisTemplate stringRedisTemplate;

    /** 限流 Lua 脚本 */
    private final DefaultRedisScript<Long> limitScript;

    /**
     * 拦截单个或多个叠加的 {@link LimitPoint} 注解，按声明顺序依次校验限流配额。
     *
     * @param joinPoint 切入点
     */
    @Before("@annotation(cn.lili.cache.limit.annotation.LimitPoint) || @annotation(cn.lili.cache.limit.annotation.LimitPoints)")
    public void interceptor(JoinPoint joinPoint) {
        if (!(joinPoint.getSignature() instanceof MethodSignature signature)) {
            return;
        }
        Class<?> targetClass = joinPoint.getTarget() != null ? joinPoint.getTarget().getClass() : null;
        Method targetMethod = AopUtils.getMostSpecificMethod(signature.getMethod(), targetClass);
        LimitPoint[] limitPoints = targetMethod.getAnnotationsByType(LimitPoint.class);
        if (limitPoints.length == 0) {
            limitPoints = signature.getMethod().getAnnotationsByType(LimitPoint.class);
        }
        for (LimitPoint limitPoint : limitPoints) {
            checkLimit(joinPoint, targetMethod, limitPoint);
        }
    }

    /**
     * 执行单条限流规则的键构造、Redis 原子计数与超限拦截。
     *
     * @param joinPoint  切入点
     * @param method     目标方法
     * @param limitPoint 限流注解规则
     */
    private void checkLimit(JoinPoint joinPoint, Method method, LimitPoint limitPoint) {
        String cacheKey;
        try {
            cacheKey = buildCacheKey(joinPoint, method, limitPoint);
        } catch (Exception e) {
            handleLimitFailure(limitPoint, StringUtils.defaultString(limitPoint.key()), "限流键表达式解析失败", e);
            return;
        }

        int limitPeriod = limitPoint.period();
        int limitCount = limitPoint.limit();
        List<String> keys = List.of(cacheKey);
        try {
            Long count = stringRedisTemplate.execute(
                    limitScript,
                    keys,
                    String.valueOf(limitCount),
                    String.valueOf(limitPeriod)
            );
            if (count == null) {
                handleLimitFailure(limitPoint, cacheKey, "Redis 限流脚本返回空计数", null);
                return;
            }
            log.debug("限流检查 name={}, key={}, current={}, limit={}, period={}s",
                    limitPoint.name(), cacheKey, count, limitCount, limitPeriod);
            if (count > limitCount) {
                log.warn("触发接口限流 name={}, key={}, current={}, limit={}, period={}s",
                        limitPoint.name(), cacheKey, count, limitCount, limitPeriod);
                throw new ServiceException(ResultCode.LIMIT_ERROR);
            }
        } catch (ServiceException e) {
            throw e;
        } catch (Exception e) {
            handleLimitFailure(limitPoint, cacheKey, "Redis 限流执行异常", e);
        }
    }

    /**
     * 根据限流维度与可选 SpEL 参数表达式拼接完整 Redis 限流键。
     * <p>保持原有 {@code IP}（{@code prefix + key + ip}）与 {@code CUSTOMER}（{@code prefix + key}）键格式向后兼容；
     * {@code USER} 维度通过 {@code :user:} 与 {@code :ip:} 命名空间隔离已登录用户与匿名回退请求。
     *
     * @param joinPoint  切入点
     * @param method     目标方法
     * @param limitPoint 限流注解规则
     * @return Redis 限流键
     */
    private String buildCacheKey(JoinPoint joinPoint, Method method, LimitPoint limitPoint) {
        StringBuilder keyBuilder = new StringBuilder();
        keyBuilder.append(StringUtils.defaultString(limitPoint.prefix()));
        keyBuilder.append(StringUtils.defaultString(limitPoint.key()));

        LimitTypeEnums limitType = limitPoint.limitType();
        if (limitType == LimitTypeEnums.IP) {
            keyBuilder.append(resolveClientIp());
        } else if (limitType == LimitTypeEnums.USER) {
            keyBuilder.append(resolveUserOrIpKey());
        }

        if (StringUtils.isNotBlank(limitPoint.keyExpression())) {
            String exprValue = evaluateKeyExpression(joinPoint, method, limitPoint.keyExpression());
            if (StringUtils.isNotBlank(exprValue)) {
                keyBuilder.append(':').append(exprValue);
            } else if (limitType == LimitTypeEnums.CUSTOMER) {
                // 参数维度求值为空时回退到客户端 IP 隔离，防止空参请求绕过或互相误锁
                keyBuilder.append(":ip:").append(resolveClientIp());
            } else {
                keyBuilder.append(":empty");
            }
        }
        return keyBuilder.toString();
    }

    /**
     * 解析当前登录用户限流标识；未登录或缺少用户 ID 时自动回退为客户端真实 IP。
     *
     * @return 带命名空间前缀的用户或 IP 标识片段
     */
    private String resolveUserOrIpKey() {
        AuthUser currentUser = UserContext.getCurrentUser();
        if (currentUser != null && StringUtils.isNotBlank(currentUser.getId())) {
            return ":user:" + currentUser.getId().trim();
        }
        return ":ip:" + resolveClientIp();
    }

    /**
     * 安全获取当前 HTTP 请求的客户端真实 IP；无 Web 请求上下文时返回 {@code unknown} 而不抛出空指针。
     *
     * @return 客户端真实 IP 或 {@code unknown}
     */
    private String resolveClientIp() {
        if (RequestContextHolder.getRequestAttributes() instanceof ServletRequestAttributes attrs) {
            return IpUtils.getIpAddress(attrs.getRequest());
        }
        log.debug("限流切面未获取到 ServletRequestAttributes，使用兜底标识 {}", UNKNOWN_IP);
        return UNKNOWN_IP;
    }

    /**
     * 使用只读 {@link SimpleEvaluationContext} 解析 SpEL 参数表达式，仅暴露方法参数名及 {@code p0/p1...} 位置变量。
     *
     * @param joinPoint     切入点
     * @param method        目标方法
     * @param keyExpression SpEL 表达式
     * @return 去除首尾空白后的字符串结果，求值为 {@code null} 时返回空字符串
     */
    private String evaluateKeyExpression(JoinPoint joinPoint, Method method, String keyExpression) {
        EvaluationContext context = SimpleEvaluationContext.forReadOnlyDataBinding().build();
        Object[] args = joinPoint.getArgs();
        String[] parameterNames = PARAMETER_NAME_DISCOVERER.getParameterNames(method);
        if (args != null) {
            for (int i = 0; i < args.length; i++) {
                context.setVariable("p" + i, args[i]);
                if (parameterNames != null && i < parameterNames.length && parameterNames[i] != null) {
                    context.setVariable(parameterNames[i], args[i]);
                }
            }
        }
        Expression expression = EXPRESSION_CACHE.computeIfAbsent(keyExpression, SPEL_PARSER::parseExpression);
        Object value = expression.getValue(context);
        return value == null ? "" : value.toString().trim();
    }

    /**
     * 统一处理限流组件异常或空计数：根据 {@link LimitPoint#failOpen()} 决定告警放行或 fail-closed 拒绝。
     *
     * @param limitPoint 限流注解规则
     * @param cacheKey   限流键
     * @param reason     失败原因说明
     * @param cause      原始异常，可为空
     */
    private void handleLimitFailure(LimitPoint limitPoint, String cacheKey, String reason, Exception cause) {
        if (limitPoint.failOpen()) {
            log.warn("限流异常按 fail-open 策略放行 name={}, key={}, reason={}",
                    limitPoint.name(), cacheKey, reason, cause);
            return;
        }
        log.warn("限流异常按 fail-closed 策略拒绝 name={}, key={}, reason={}",
                limitPoint.name(), cacheKey, reason, cause);
        throw new ServiceException(ResultCode.LIMIT_ERROR);
    }
}
