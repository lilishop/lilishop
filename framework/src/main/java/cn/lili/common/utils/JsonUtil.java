package cn.lili.common.utils;

import cn.hutool.core.text.CharSequenceUtil;
import com.fasterxml.jackson.annotation.JsonInclude;
import tools.jackson.databind.DeserializationFeature;
import tools.jackson.databind.json.JsonMapper;

/**
 * 基于 Spring Boot 4 原生 Jackson 3 的统一 JSON 序列化与反序列化工具类。
 * <p>默认行为与原项目习惯保持兼容：
 * <ul>
 *     <li>反序列化自动忽略未知字段，兼容外部三方接口及历史配置表扩展字段；</li>
 *     <li>序列化默认省略 {@code null} 字段，保持 JWT 令牌与外部支付请求体紧凑；</li>
 *     <li>入参为空或空白字符串时安全返回 {@code null}，避免调用方出现空指针。</li>
 * </ul>
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public final class JsonUtil {

    /** 线程安全的全局 Jackson 3 映射器 */
    private static final JsonMapper MAPPER = JsonMapper.builder()
            .disable(DeserializationFeature.FAIL_ON_UNKNOWN_PROPERTIES)
            .changeDefaultPropertyInclusion(v -> v.withValueInclusion(JsonInclude.Include.NON_NULL))
            .build();

    private JsonUtil() {
    }

    /**
     * 将对象序列化为 JSON 字符串；对象为 {@code null} 时返回 {@code null}。
     *
     * @param value 待序列化对象
     * @return JSON 字符串
     */
    public static String toJson(Object value) {
        if (value == null) {
            return null;
        }
        return MAPPER.writeValueAsString(value);
    }

    /**
     * 将 JSON 字符串反序列化为指定类型对象；JSON 为空或全空白时返回 {@code null}。
     *
     * @param json  JSON 字符串
     * @param clazz 目标类型
     * @param <T>   目标泛型
     * @return 反序列化后的对象，空白输入时返回 {@code null}
     */
    public static <T> T fromJson(String json, Class<T> clazz) {
        if (CharSequenceUtil.isBlank(json)) {
            return null;
        }
        return MAPPER.readValue(json, clazz);
    }

    /**
     * 获取共享的不可变 Jackson 3 {@link JsonMapper} 实例。
     *
     * @return 共享 {@link JsonMapper}
     */
    public static JsonMapper mapper() {
        return MAPPER;
    }
}
