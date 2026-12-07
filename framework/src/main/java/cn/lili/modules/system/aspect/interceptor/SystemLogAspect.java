package cn.lili.modules.system.aspect.interceptor;

import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.utils.IpUtils;
import cn.lili.common.utils.SpelUtil;
import cn.lili.common.utils.ThreadPoolUtil;
import cn.lili.modules.permission.entity.vo.SystemLogVO;
import cn.lili.modules.permission.service.SystemLogService;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import jakarta.servlet.http.HttpServletRequest;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.aspectj.lang.JoinPoint;
import org.aspectj.lang.ProceedingJoinPoint;
import org.aspectj.lang.annotation.Around;
import org.aspectj.lang.annotation.Aspect;
import org.aspectj.lang.annotation.Pointcut;
import org.aspectj.lang.reflect.MethodSignature;
import org.springframework.stereotype.Component;
import org.springframework.util.StringUtils;
import org.springframework.web.context.request.RequestContextHolder;
import org.springframework.web.context.request.ServletRequestAttributes;

import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;

/**
 * Spring AOP实现日志管理。
 * <p>采用 {@code @Around} 环绕通知配合栈内局部变量记录耗时，避免使用 {@link ThreadLocal} 在异常或提前返回路径上产生内存泄漏与线程复用串数据问题。
 *
 * @author Chopper
 */
@Aspect
@Component
@Slf4j
@RequiredArgsConstructor
public class SystemLogAspect {

    /** 系统日志服务 */
    private final SystemLogService systemLogService;

    /**
     * Controller层切点,注解方式
     */
    @Pointcut("@annotation(cn.lili.modules.system.aspect.annotation.SystemLogPoint)")
    public void controllerAspect() {

    }

    /**
     * 环绕通知：记录接口执行耗时，并在目标方法正常返回非空结果后异步保存系统操作日志。
     * 若目标方法抛出异常则直接向外传播，不记录操作日志且无线程状态残留。
     *
     * @param joinPoint 环绕切点
     * @return 目标方法返回值
     * @throws Throwable 目标方法抛出的原始异常
     */
    @Around("controllerAspect()")
    public Object around(ProceedingJoinPoint joinPoint) throws Throwable {
        long beginTime = System.currentTimeMillis();
        Object rvt = joinPoint.proceed();
        recordSystemLog(joinPoint, rvt, beginTime);
        return rvt;
    }

    /**
     * 组装并异步提交系统操作日志，任何日志组装异常均内部兜底记录，不影响主业务返回。
     *
     * @param joinPoint 切点
     * @param rvt       目标方法返回值
     * @param beginTime 方法开始时间戳（毫秒）
     */
    private void recordSystemLog(JoinPoint joinPoint, Object rvt, long beginTime) {
        try {
            if (rvt == null) {
                return;
            }

            if (!(RequestContextHolder.getRequestAttributes() instanceof ServletRequestAttributes attrs)) {
                return;
            }
            HttpServletRequest currentRequest = attrs.getRequest();

            Map<String, String> map = spelFormat(joinPoint, rvt);
            String description = Objects.toString(map.get("description"), "");
            String customerLog = Objects.toString(map.get("customerLog"), "");

            Map<String, String[]> logParams = currentRequest.getParameterMap();
            AuthUser authUser = UserContext.getCurrentUser();
            SystemLogVO systemLogVO = new SystemLogVO();

            if (authUser == null) {
                // 未登录请求记录游客标识 -2
                systemLogVO.setStoreId(-2L);
                systemLogVO.setUsername("游客");
            } else {
                // 如果是商家则记录商家id，否则记录-1，代表平台id
                systemLogVO.setStoreId(UserEnums.STORE.equals(authUser.getRole())
                        ? Long.parseLong(authUser.getStoreId()) : -1L);
                systemLogVO.setUsername(authUser.getUsername());
            }

            // 日志标题
            systemLogVO.setName(description);
            // 日志请求url
            systemLogVO.setRequestUrl(currentRequest.getRequestURI());
            // 请求方式
            systemLogVO.setRequestType(currentRequest.getMethod());
            // 请求参数
            systemLogVO.setMapToParams(logParams);
            // 请求IP
            systemLogVO.setIp(IpUtils.getIpAddress(currentRequest));
            // 写入自定义日志内容
            systemLogVO.setCustomerLog(customerLog);
            // 请求耗时（毫秒，下限保护为 0，避免时钟回拨产生负数）
            long usedTime = Math.max(0L, System.currentTimeMillis() - beginTime);
            systemLogVO.setCostTime((int) Math.min(usedTime, Integer.MAX_VALUE));
            // 调用线程池异步保存
            ThreadPoolUtil.getPool().execute(new SaveSystemLogThread(systemLogVO, systemLogService));
        } catch (Exception e) {
            log.error("系统日志保存异常", e);
        }
    }

    /**
     * 获取注解中对方法的描述信息与 SpEL 自定义日志内容。
     *
     * @param joinPoint 切点
     * @param rvt       目标方法返回值
     * @return 包含 {@code description} 与 {@code customerLog} 的映射
     */
    private static Map<String, String> spelFormat(JoinPoint joinPoint, Object rvt) {
        MethodSignature signature = (MethodSignature) joinPoint.getSignature();
        SystemLogPoint systemLogPoint = signature.getMethod().getAnnotation(SystemLogPoint.class);
        if (systemLogPoint == null) {
            return Collections.emptyMap();
        }
        String description = Objects.toString(systemLogPoint.description(), "");
        String customerLogExpr = systemLogPoint.customerLog();
        String customerLog = StringUtils.hasText(customerLogExpr)
                ? Objects.toString(SpelUtil.compileParams(joinPoint, rvt, customerLogExpr), "")
                : "";

        Map<String, String> result = new HashMap<>(2);
        result.put("description", description);
        result.put("customerLog", customerLog);
        return result;
    }

    /**
     * 异步保存系统日志任务
     */
    private static class SaveSystemLogThread implements Runnable {
        /** 待保存的系统日志视图对象 */
        private final SystemLogVO systemLogVO;
        /** 系统日志服务 */
        private final SystemLogService systemLogService;

        public SaveSystemLogThread(SystemLogVO systemLogVO, SystemLogService systemLogService) {
            this.systemLogVO = systemLogVO;
            this.systemLogService = systemLogService;
        }

        @Override
        public void run() {
            try {
                systemLogService.saveLog(systemLogVO);
            } catch (Exception e) {
                log.error("系统日志保存异常,内容{}：", systemLogVO, e);
            }
        }
    }
}
