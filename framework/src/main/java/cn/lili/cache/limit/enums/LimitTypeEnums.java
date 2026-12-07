package cn.lili.cache.limit.enums;


/**
 * redis 限流类型
 *
 * @author Chopper
 * @since 2018年2月02日 下午4:58:52
 */

public enum LimitTypeEnums {
    /**
     * 自定义 key（默认全局限流；配合 {@code keyExpression} 可按手机号等业务参数维度限流）
     */
    CUSTOMER,
    /**
     * 根据请求者真实 IP 限流（{@code key + ip}，依赖容器可信代理头解析）
     */
    IP,
    /**
     * 根据当前登录用户 ID 限流（已登录使用 {@code :user:{userId}}，未登录自动回退为 {@code :ip:{ip}}）
     */
    USER
}
