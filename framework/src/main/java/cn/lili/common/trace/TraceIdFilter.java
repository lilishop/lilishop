package cn.lili.common.trace;

import cn.hutool.core.text.CharSequenceUtil;
import jakarta.servlet.FilterChain;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import org.springframework.core.Ordered;
import org.springframework.core.annotation.Order;
import org.springframework.stereotype.Component;
import org.springframework.web.filter.OncePerRequestFilter;

import java.io.IOException;

/**
 * 全链路请求追踪号过滤器。
 * <p>以最高优先级（{@link Ordered#HIGHEST_PRECEDENCE}）运行在 Spring Security 与业务控制器之前：
 * <ol>
 *     <li>优先复用上游网关或前端传入的合法 {@code X-Trace-Id}，缺失或含非法字符时自动生成 16 位十六进制追踪号；</li>
 *     <li>写入 SLF4J MDC（{@code traceId}）与 HTTP 响应头 {@code X-Trace-Id}，实现日志、响应头与响应体三处对齐；</li>
 *     <li>在 {@code finally} 块中恢复或清理 MDC，杜绝 Servlet 容器线程池复用导致追踪号串号。</li>
 * </ol>
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Component
@Order(Ordered.HIGHEST_PRECEDENCE)
public class TraceIdFilter extends OncePerRequestFilter {

    /**
     * 为每次 HTTP 请求绑定追踪号上下文，并在响应头回传 {@code X-Trace-Id}。
     *
     * @param request     HTTP 请求
     * @param response    HTTP 响应
     * @param filterChain 过滤器链
     * @throws ServletException 过滤链处理异常时抛出
     * @throws IOException      I/O 异常时抛出
     */
    @Override
    protected void doFilterInternal(HttpServletRequest request,
                                    HttpServletResponse response,
                                    FilterChain filterChain) throws ServletException, IOException {
        String previousTraceId = TraceIdContext.getTraceId();
        String traceId = TraceIdContext.resolveOrGenerate(request.getHeader(TraceIdContext.HEADER_TRACE_ID));
        TraceIdContext.setTraceId(traceId);
        response.setHeader(TraceIdContext.HEADER_TRACE_ID, traceId);
        try {
            filterChain.doFilter(request, response);
        } finally {
            if (CharSequenceUtil.isNotBlank(previousTraceId)) {
                TraceIdContext.setTraceId(previousTraceId);
            } else {
                TraceIdContext.clear();
            }
        }
    }
}
