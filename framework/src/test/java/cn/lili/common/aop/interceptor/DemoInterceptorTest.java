package cn.lili.common.aop.interceptor;

import cn.lili.common.aop.annotation.DemoSite;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.SystemSettingProperties;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 演示站点写操作拦截器单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-07
 */
class DemoInterceptorTest {

    /** 动态安全设置关闭演示站点保护时应放行，不受静态 YAML 字段影响。 */
    @Test
    void doAfter_allowsWriteWhenDynamicDemoSiteIsDisabled() {
        SystemSettingProperties properties = mock(SystemSettingProperties.class);
        when(properties.getDemoSite()).thenReturn(false);
        when(properties.getIsDemoSite()).thenReturn(true);

        DemoInterceptor interceptor = new DemoInterceptor(properties);
        assertDoesNotThrow(() -> interceptor.doAfter(mock(DemoSite.class)));

        verify(properties).getDemoSite();
        verify(properties, never()).getIsDemoSite();
    }

    /** 动态安全设置开启演示站点保护时应抛出 DEMO_SITE_EXCEPTION 拦截写操作。 */
    @Test
    void doAfter_throwsDemoSiteExceptionWhenDynamicDemoSiteIsEnabled() {
        SystemSettingProperties properties = mock(SystemSettingProperties.class);
        when(properties.getDemoSite()).thenReturn(true);

        DemoInterceptor interceptor = new DemoInterceptor(properties);
        ServiceException ex = assertThrows(ServiceException.class, () -> interceptor.doAfter(mock(DemoSite.class)));
        assertEquals(ResultCode.DEMO_SITE_EXCEPTION, ex.getResultCode());
    }

    /** 未配置数据库安全设置且未开启 YAML 开关时，默认关闭演示站点拦截。 */
    @Test
    void defaultSystemSettingProperties_disablesDemoSiteByDefault() {
        SystemSettingProperties properties = new SystemSettingProperties();
        assertFalse(Boolean.TRUE.equals(properties.getDemoSite()));
    }
}
