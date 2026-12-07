package cn.lili.common.aop.interceptor;

import cn.lili.common.aop.annotation.DemoSite;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.SystemSettingProperties;
import lombok.RequiredArgsConstructor;
import org.aspectj.lang.annotation.Aspect;
import org.aspectj.lang.annotation.Before;
import org.springframework.stereotype.Component;

/**
 * 演示站点拦截
 * DemoInterceptor
 *
 * @author Chopper
 * @version v1.0
 * 2021-05-12 17:55
 */
@Component
@Aspect
@RequiredArgsConstructor
public class DemoInterceptor {

    /** 系统基础配置属性 */
    private final SystemSettingProperties systemSettingProperties;

    /**
     * 拦截标注 {@link DemoSite} 的写操作接口。
     * <p>
     * 通过 {@link SystemSettingProperties#getDemoSite()} 优先读取数据库安全设置（SECURITY_SETTING）中的演示站点开关，
     * 数据库未配置时再回退到 YAML 默认值，确保后台实时开关生效。
     *
     * @param demoSite 演示站点拦截注解
     */
    @Before("@annotation(demoSite)")
    public void doAfter(DemoSite demoSite) {
        if (Boolean.TRUE.equals(systemSettingProperties.getDemoSite())) {
            throw new ServiceException(ResultCode.DEMO_SITE_EXCEPTION);
        }
    }

}
