package cn.lili.common.trace;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.utils.ResponseUtil;
import cn.lili.common.vo.ResultMessage;
import jakarta.servlet.FilterChain;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import tools.jackson.databind.json.JsonMapper;

import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * 全链路追踪号过滤器、MDC 上下文清理、防日志注入及统一响应体透传单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class TraceIdFilterTest {

    private final TraceIdFilter filter = new TraceIdFilter();

    /**
     * 每条用例结束后兜底清理 MDC，避免测试线程污染。
     */
    @AfterEach
    void tearDown() {
        TraceIdContext.clear();
    }

    /**
     * 未传入请求头时自动生成 16 位十六进制追踪号，在过滤链内写入 MDC、响应头与统一响应体，请求结束后自动清理 MDC。
     */
    @Test
    void generatesTraceIdAndPropagatesToHeaderResultUtilAndResponseUtil() throws Exception {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/buyer/order/order");
        MockHttpServletResponse response = new MockHttpServletResponse();
        AtomicReference<String> insideMdc = new AtomicReference<>();
        AtomicReference<ResultMessage<Object>> resultRef = new AtomicReference<>();
        AtomicReference<Map<String, Object>> mapRef = new AtomicReference<>();

        FilterChain chain = (req, res) -> {
            insideMdc.set(TraceIdContext.getTraceId());
            resultRef.set(ResultUtil.error(ResultCode.PARAMS_ERROR));
            mapRef.set(ResponseUtil.resultMap(false, 401, "未登录或token失效"));
        };

        filter.doFilter(request, response, chain);

        String traceId = insideMdc.get();
        assertNotNull(traceId);
        assertTrue(traceId.matches("^[0-9a-f]{16}$"));
        assertEquals(traceId, response.getHeader(TraceIdContext.HEADER_TRACE_ID));
        assertEquals(traceId, resultRef.get().getTraceId());
        assertEquals(traceId, mapRef.get().get("traceId"));
        assertNull(TraceIdContext.getTraceId());
    }

    /**
     * 上游网关传入合法 X-Trace-Id 时原样复用，保持跨服务链路一致。
     */
    @Test
    void reusesValidIncomingTraceIdHeader() throws Exception {
        MockHttpServletRequest request = new MockHttpServletRequest("POST", "/manager/goods/audit");
        request.addHeader(TraceIdContext.HEADER_TRACE_ID, "gw-trace_2026.1205-01");
        MockHttpServletResponse response = new MockHttpServletResponse();
        AtomicReference<String> insideMdc = new AtomicReference<>();

        filter.doFilter(request, response, (req, res) -> insideMdc.set(TraceIdContext.getTraceId()));

        assertEquals("gw-trace_2026.1205-01", insideMdc.get());
        assertEquals("gw-trace_2026.1205-01", response.getHeader(TraceIdContext.HEADER_TRACE_ID));
        assertNull(TraceIdContext.getTraceId());
    }

    /**
     * 包含换行符、空格、过短或超长的恶意 X-Trace-Id 请求头必须被丢弃并重新生成，防止日志注入。
     */
    @ParameterizedTest
    @ValueSource(strings = {
            "short",
            "bad\r\ninjected-log-line",
            "bad trace with spaces",
            "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
    })
    void rejectsUnsafeIncomingTraceIdHeaders(String unsafeHeader) throws Exception {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/buyer/goods");
        request.addHeader(TraceIdContext.HEADER_TRACE_ID, unsafeHeader);
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, (req, res) -> {
        });

        String assigned = response.getHeader(TraceIdContext.HEADER_TRACE_ID);
        assertNotNull(assigned);
        assertNotEquals(unsafeHeader, assigned);
        assertTrue(assigned.matches("^[0-9a-f]{16}$"));
    }

    /**
     * 下游抛出未捕获异常时仍必须清理 MDC，防止线程池复用造成串号。
     */
    @Test
    void clearsMdcEvenWhenDownstreamThrows() {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/buyer/boom");
        MockHttpServletResponse response = new MockHttpServletResponse();

        assertThrows(IllegalStateException.class, () -> filter.doFilter(request, response, (req, res) -> {
            assertNotNull(TraceIdContext.getTraceId());
            throw new IllegalStateException("boom");
        }));

        assertNull(TraceIdContext.getTraceId());
    }

    /**
     * 异步任务包装器应透传父线程 traceId，并在工作线程结束后恢复原 MDC。
     */
    @Test
    void wrapPropagatesTraceIdAndRestoresWorkerMdc() throws Exception {
        TraceIdContext.setTraceId("parent-trace-0001");
        AtomicReference<String> workerObserved = new AtomicReference<>();
        AtomicReference<String> workerAfter = new AtomicReference<>();
        Runnable wrapped = TraceIdContext.wrap(() -> workerObserved.set(TraceIdContext.getTraceId()));
        TraceIdContext.clear();

        Thread worker = new Thread(() -> {
            TraceIdContext.setTraceId("worker-old-trace");
            wrapped.run();
            workerAfter.set(TraceIdContext.getTraceId());
            TraceIdContext.clear();
        });
        worker.start();
        worker.join(3000);

        assertEquals("parent-trace-0001", workerObserved.get());
        assertEquals("worker-old-trace", workerAfter.get());
    }

    /**
     * 非 HTTP 场景下（MDC 无 traceId）序列化 ResultMessage 不输出 traceId 字段，保持 JSON 契约向后兼容。
     */
    @Test
    void omitsTraceIdFromJsonWhenNoActiveTrace() {
        TraceIdContext.clear();
        ResultMessage<String> msg = ResultUtil.data("ok");
        String json = JsonMapper.builder().build().writeValueAsString(msg);

        assertFalse(json.contains("traceId"));
    }
}
