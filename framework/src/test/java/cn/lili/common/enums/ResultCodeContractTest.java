package cn.lili.common.enums;

import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

/**
 * {@link ResultCode} API 错误码契约测试。
 * 保证全量枚举值数字错误码全局唯一，且核心认证与品牌错误码不发生碰撞。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class ResultCodeContractTest {

    /**
     * 验证所有 ResultCode 枚举常量的数字 code 全局唯一，杜绝新增或修改枚举时引入错误码碰撞。
     */
    @Test
    void allResultCodesShouldHaveUniqueNumericCodeAndNonBlankMessage() {
        Map<Integer, List<String>> codeToNames = new LinkedHashMap<>();
        for (ResultCode rc : ResultCode.values()) {
            assertNotNull(rc.code(), () -> rc.name() + " code 不能为空");
            assertNotNull(rc.message(), () -> rc.name() + " message 不能为空");
            assertFalse(rc.message().isBlank(), () -> rc.name() + " message 不能为空白");
            codeToNames.computeIfAbsent(rc.code(), k -> new ArrayList<>()).add(rc.name());
        }

        List<String> collisions = codeToNames.entrySet().stream()
                .filter(e -> e.getValue().size() > 1)
                .map(e -> e.getKey() + "=" + e.getValue())
                .toList();

        assertTrue(collisions.isEmpty(), "发现重复的 ResultCode 数字错误码: " + collisions);
    }

    /**
     * 验证核心用户认证错误码（20002-20005）保持稳定且与品牌错误码（14005-14008）彻底隔离。
     */
    @Test
    void authAndBrandCodesShouldRemainDistinctAndStable() {
        assertEquals(20002, ResultCode.USER_NOT_EXIST.code());
        assertEquals(20003, ResultCode.USER_NOT_LOGIN.code());
        assertEquals(20004, ResultCode.USER_AUTH_EXPIRED.code());
        assertEquals(20005, ResultCode.USER_AUTHORITY_ERROR.code());

        assertNotEquals(ResultCode.USER_NOT_LOGIN.code(), ResultCode.BRAND_USE_DISABLE_ERROR.code());
        assertNotEquals(ResultCode.USER_AUTH_EXPIRED.code(), ResultCode.BRAND_NOT_EXIST.code());
        assertNotEquals(ResultCode.USER_AUTHORITY_ERROR.code(), ResultCode.BRAND_BIND_GOODS_ERROR.code());
    }
}
