package cn.lili.cache.limit.annotation;


import cn.lili.cache.limit.enums.LimitTypeEnums;

import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Inherited;
import java.lang.annotation.Repeatable;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/**
 * 限流注解，支持通过 {@link Repeatable} 在同一接口上叠加多维度规则（如 IP + 手机号）。
 *
 * @author Chopper
 * @since 2018-02-05
 */
@Target({ElementType.METHOD, ElementType.TYPE})
@Retention(RetentionPolicy.RUNTIME)
@Inherited
@Documented
@Repeatable(LimitPoints.class)
public @interface LimitPoint {
    /**
     * 资源的名字 无实际意义，用于日志定位与告警排查
     *
     * @return String
     */
    String name() default "";

    /**
     * 资源的 key
     * <p>
     * 当 {@link #limitType()} 为 {@link LimitTypeEnums#CUSTOMER} 时，作为基础全局 key（可配合 {@link #keyExpression()} 追加业务参数维度）；
     * 为 {@link LimitTypeEnums#IP} 时，限流条件为 {@code key + ip}；
     * 为 {@link LimitTypeEnums#USER} 时，限流条件为 {@code key + ":user:" + userId}（未登录回退为 {@code ":ip:" + ip}）。
     *
     * @return String
     */
    String key() default "";

    /**
     * 可选 SpEL 参数表达式（如 {@code "#mobile"}），用于在基础维度之后追加业务参数维度。
     * <p>拦截器使用只读 {@code SimpleEvaluationContext} 求值，仅支持参数属性读取，禁止类型引用与任意方法调用。
     *
     * @return SpEL 表达式，默认为空表示不追加参数维度
     */
    String keyExpression() default "";

    /**
     * Key 的 Redis 前缀，可选
     *
     * @return String
     */
    String prefix() default "";

    /**
     * 给定的时间窗口，单位：秒
     *
     * @return int
     */
    int period() default 60;

    /**
     * 时间窗口内允许的最大访问次数
     *
     * @return int
     */
    int limit() default 10;

    /**
     * 限流维度类型：支持 IP、登录用户（USER）与自定义 key（CUSTOMER），默认 IP。
     *
     * @return LimitTypeEnums
     */
    LimitTypeEnums limitType() default LimitTypeEnums.IP;

    /**
     * 当 Redis 不可用、脚本返回空计数或表达式解析失败时的降级策略。
     * {@code true}（默认，fail-open）记录告警并放行；{@code false}（fail-closed）记录告警并抛出 {@code ResultCode.LIMIT_ERROR}（HTTP 429）。
     *
     * @return 是否故障放行
     */
    boolean failOpen() default true;
}