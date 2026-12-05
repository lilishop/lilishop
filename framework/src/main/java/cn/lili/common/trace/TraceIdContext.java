package cn.lili.common.trace;

import cn.hutool.core.text.CharSequenceUtil;
import org.slf4j.MDC;

import java.util.concurrent.ThreadLocalRandom;
import java.util.regex.Pattern;

/**
 * 全链路请求追踪号（TraceId）上下文工具类。
 * <p>统一管理 SLF4J {@link MDC} 中的 {@code traceId} 读写、上游请求头白名单校验（防范 CRLF 与日志注入）
 * 以及跨线程任务上下文透传。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
public final class TraceIdContext {

    /** HTTP 请求与响应透传的追踪号请求头名 */
    public static final String HEADER_TRACE_ID = "X-Trace-Id";

    /** SLF4J MDC 中的追踪号键名 */
    public static final String MDC_TRACE_ID_KEY = "traceId";

    /** 允许复用的上游 TraceId 白名单正则：8~64 位字母、数字、点、横杠或下划线，拦截换行与控制字符 */
    private static final Pattern SAFE_TRACE_ID_PATTERN = Pattern.compile("^[A-Za-z0-9._-]{8,64}$");

    private TraceIdContext() {
    }

    /**
     * 读取当前线程 MDC 中绑定的追踪号。
     *
     * @return 当前追踪号；未绑定时返回 {@code null}
     */
    public static String getTraceId() {
        return MDC.get(MDC_TRACE_ID_KEY);
    }

    /**
     * 向当前线程 MDC 写入追踪号；为空白时自动移除避免写入空串。
     *
     * @param traceId 追踪号
     */
    public static void setTraceId(String traceId) {
        if (CharSequenceUtil.isBlank(traceId)) {
            MDC.remove(MDC_TRACE_ID_KEY);
            return;
        }
        MDC.put(MDC_TRACE_ID_KEY, traceId);
    }

    /**
     * 清理当前线程 MDC 中的追踪号，防止线程池复用导致请求间串号。
     */
    public static void clear() {
        MDC.remove(MDC_TRACE_ID_KEY);
    }

    /**
     * 解析并校验上游透传的追踪号；若为空或不符合安全白名单规则，则生成新的 16 位十六进制随机追踪号。
     *
     * @param incomingHeader 上游请求头传入的追踪号，可为空
     * @return 合法可用的追踪号
     */
    public static String resolveOrGenerate(String incomingHeader) {
        if (incomingHeader != null) {
            String trimmed = incomingHeader.trim();
            if (SAFE_TRACE_ID_PATTERN.matcher(trimmed).matches()) {
                return trimmed;
            }
        }
        return generateTraceId();
    }

    /**
     * 生成 16 位小写十六进制随机追踪号（基于 {@link ThreadLocalRandom} 无锁生成）。
     *
     * @return 16 位十六进制追踪号
     */
    public static String generateTraceId() {
        long value = ThreadLocalRandom.current().nextLong();
        return String.format("%016x", value);
    }

    /**
     * 包装异步任务，将调用线程当前的 {@code traceId} 透传至工作线程并在执行结束后自动恢复清理。
     *
     * @param task 原始异步任务
     * @return 携带追踪号上下文的包装任务
     */
    public static Runnable wrap(Runnable task) {
        if (task == null) {
            return null;
        }
        String parentTraceId = getTraceId();
        return () -> {
            String previous = getTraceId();
            try {
                if (CharSequenceUtil.isNotBlank(parentTraceId)) {
                    setTraceId(parentTraceId);
                } else {
                    clear();
                }
                task.run();
            } finally {
                if (CharSequenceUtil.isNotBlank(previous)) {
                    setTraceId(previous);
                } else {
                    clear();
                }
            }
        };
    }
}
