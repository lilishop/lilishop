package cn.lili.common.security.support;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.enums.UserEnums;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.beans.factory.UnsatisfiedDependencyException;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 登录失败限流与防爆破锁定支持组件单元测试
 * 验证原子密码错误计数、大小写规范化、达到阈值临时锁定及成功清除机制
 *
 * @author Bulbasaur
 * @since 2026-11-11
 */
@ExtendWith(MockitoExtension.class)
public class LoginFailLimitSupportTest {

    @Mock
    private Cache cache;

    @InjectMocks
    private LoginFailLimitSupport loginFailLimitSupport;

    private final String username = "test_user";
    private final String lockKey = CachePrefix.LOGIN_TIME_LIMIT.getPrefix(UserEnums.MEMBER) + username;

    /** 验证缓存依赖缺失时直接拒绝装配，避免执行登录限流时才发现依赖为空。 */
    @Test
    void missingCachePreventsInitialization() {
        try (var context = new AnnotationConfigApplicationContext()) {
            context.register(LoginFailLimitSupport.class);
            assertThrows(UnsatisfiedDependencyException.class, context::refresh);
        }
    }

    @Test
    @DisplayName("测试未达到重试上限时不触发锁定")
    public void testCheckLoginLockUnderLimit() {
        when(cache.get(lockKey)).thenReturn(null);
        assertDoesNotThrow(() -> loginFailLimitSupport.checkLoginLock(UserEnums.MEMBER, username));

        when(cache.get(lockKey)).thenReturn(3);
        assertDoesNotThrow(() -> loginFailLimitSupport.checkLoginLock(UserEnums.MEMBER, username));
    }

    @Test
    @DisplayName("测试达到重试上限(5次)时抛出锁定异常，且大小写与空白变体共享同一锁定键")
    public void testCheckLoginLockOverLimitAndCaseNormalized() {
        when(cache.get(lockKey)).thenReturn(5);

        ServiceException exception = assertThrows(ServiceException.class, () ->
                loginFailLimitSupport.checkLoginLock(UserEnums.MEMBER, "  Test_User ")
        );

        assertThat(exception.getResultCode()).isEqualTo(ResultCode.USER_PASSWORD_ERROR_LOCKED);
        assertThat(exception.getMessage()).contains("密码连续错误超过 5 次，账号已临时锁定");
    }

    @Test
    @DisplayName("测试首次输错密码时通过原子 incr 记录失败次数并返回剩余可重试次数")
    public void testRecordPasswordFailFirstTime() {
        // Cache#incr 采用 0 起始语义：首次调用返回 0，代表写入后的当前失败次数为 1
        when(cache.incr(lockKey, 1800L)).thenReturn(0L);

        ServiceException exception = assertThrows(ServiceException.class, () ->
                loginFailLimitSupport.recordPasswordFail(UserEnums.MEMBER, "TEST_USER")
        );

        assertThat(exception.getResultCode()).isEqualTo(ResultCode.USER_PASSWORD_ERROR);
        assertThat(exception.getMessage()).contains("您还可以尝试 4 次");
        verify(cache).incr(eq(lockKey), eq(1800L));
    }

    @Test
    @DisplayName("测试输错密码达到第5次时直接触发锁定")
    public void testRecordPasswordFailReachLimit() {
        // 第 5 次失败时，incr 返回自增前旧值 4，自增后为 5
        when(cache.incr(lockKey, 1800L)).thenReturn(4L);

        ServiceException exception = assertThrows(ServiceException.class, () ->
                loginFailLimitSupport.recordPasswordFail(UserEnums.MEMBER, username)
        );

        assertThat(exception.getResultCode()).isEqualTo(ResultCode.USER_PASSWORD_ERROR_LOCKED);
        assertThat(exception.getMessage()).contains("账号已锁定 30 分钟");
        verify(cache).incr(eq(lockKey), eq(1800L));
    }

    @Test
    @DisplayName("测试清除失败计数时从 Redis 中删除规范化后的锁定键")
    public void testClearLoginFail() {
        loginFailLimitSupport.clearLoginFail(UserEnums.MEMBER, " Test_User ");
        verify(cache).remove(lockKey);
    }
}
