package cn.lili.cache.limit.annotation;

import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Inherited;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/**
 * 可重复限流注解容器，用于在同一接口方法上叠加多个 {@link LimitPoint} 规则（例如短信发送同时按 IP 与手机号限流）。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
@Target({ElementType.METHOD, ElementType.TYPE})
@Retention(RetentionPolicy.RUNTIME)
@Inherited
@Documented
public @interface LimitPoints {

    /**
     * 按声明顺序依次执行的限流规则数组
     *
     * @return 限流规则列表
     */
    LimitPoint[] value();
}
