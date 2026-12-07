package cn.lili.common.exception;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.security.CustomAccessDeniedHandler;
import cn.lili.common.vo.ResultMessage;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.security.access.AccessDeniedException;

import java.io.IOException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * 全局异常处理器与拒绝访问处理器 HTTP 状态码契约单元测试。
 * 验证系统级异常返回 HTTP 500、认证异常返回 401、无权访问返回 403、业务异常返回 400。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class GlobalControllerExceptionHandlerTest {

    private final GlobalControllerExceptionHandler handler = new GlobalControllerExceptionHandler();

    /**
     * 普通业务异常返回 HTTP 400 及对应业务错误码。
     */
    @Test
    void serviceException_returnsBadRequest400() {
        MockHttpServletRequest request = new MockHttpServletRequest("POST", "/buyer/order/create");
        MockHttpServletResponse response = new MockHttpServletResponse();

        ResponseEntity<ResultMessage<Object>> entity = handler.handleServiceException(
                request, new ServiceException(ResultCode.PARAMS_ERROR, "数量必须大于0"), response);

        assertEquals(HttpStatus.BAD_REQUEST, entity.getStatusCode());
        assertNotNull(entity.getBody());
        assertFalse(entity.getBody().isSuccess());
        assertEquals(ResultCode.PARAMS_ERROR.code(), entity.getBody().getCode());
        assertTrue(entity.getBody().getMessage().contains("数量必须大于0"));
    }

    /**
     * 未登录或令牌过期的业务异常返回 HTTP 401，而非 400 或 403。
     */
    @Test
    void authServiceException_returnsUnauthorized401() {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/buyer/member/info");
        MockHttpServletResponse response = new MockHttpServletResponse();

        ResponseEntity<ResultMessage<Object>> notLogin = handler.handleServiceException(
                request, new ServiceException(ResultCode.USER_NOT_LOGIN), response);
        ResponseEntity<ResultMessage<Object>> expired = handler.handleServiceException(
                request, new ServiceException(ResultCode.USER_AUTH_EXPIRED), response);

        assertEquals(HttpStatus.UNAUTHORIZED, notLogin.getStatusCode());
        assertEquals(ResultCode.USER_NOT_LOGIN.code(), notLogin.getBody().getCode());
        assertEquals(HttpStatus.UNAUTHORIZED, expired.getStatusCode());
        assertEquals(ResultCode.USER_AUTH_EXPIRED.code(), expired.getBody().getCode());
    }

    /**
     * 权限不足的业务异常返回 HTTP 403。
     */
    @Test
    void authorityServiceException_returnsForbidden403() {
        MockHttpServletRequest request = new MockHttpServletRequest("DELETE", "/manager/goods/1");
        MockHttpServletResponse response = new MockHttpServletResponse();

        ResponseEntity<ResultMessage<Object>> entity = handler.handleServiceException(
                request, new ServiceException(ResultCode.USER_AUTHORITY_ERROR), response);

        assertEquals(HttpStatus.FORBIDDEN, entity.getStatusCode());
        assertEquals(ResultCode.USER_AUTHORITY_ERROR.code(), entity.getBody().getCode());
    }

    /**
     * 触发接口限流或防重提交（LIMIT_ERROR）时返回 HTTP 429 Too Many Requests。
     */
    @Test
    void limitServiceException_returnsTooManyRequests429() {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/buyer/common/sms/LOGIN/13800138000");
        MockHttpServletResponse response = new MockHttpServletResponse();

        ResponseEntity<ResultMessage<Object>> entity = handler.handleServiceException(
                request, new ServiceException(ResultCode.LIMIT_ERROR), response);

        assertEquals(HttpStatus.TOO_MANY_REQUESTS, entity.getStatusCode());
        assertNotNull(entity.getBody());
        assertFalse(entity.getBody().isSuccess());
        assertEquals(ResultCode.LIMIT_ERROR.code(), entity.getBody().getCode());
        assertEquals(ResultCode.LIMIT_ERROR.message(), entity.getBody().getMessage());
    }

    /**
     * 未知运行时异常（如 NPE）必须返回 HTTP 500，且不将内部异常信息透出给客户端。
     */
    @Test
    void unknownRuntimeException_returnsInternalServerError500WithoutLeakingDetails() {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/buyer/goods/detail");
        MockHttpServletResponse response = new MockHttpServletResponse();

        ResponseEntity<ResultMessage<Object>> entity = handler.runtimeExceptionHandler(
                request, new NullPointerException("internal sql detail"), response);

        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, entity.getStatusCode());
        assertNotNull(entity.getBody());
        assertFalse(entity.getBody().isSuccess());
        assertEquals(ResultCode.ERROR.code(), entity.getBody().getCode());
        assertEquals(ResultCode.ERROR.message(), entity.getBody().getMessage());
    }

    /**
     * 运行时异常链中包装了业务异常时，还原为业务异常对应的 HTTP 状态码与错误码。
     */
    @Test
    void wrappedServiceException_unwrapsToBusinessStatus() {
        MockHttpServletRequest request = new MockHttpServletRequest("POST", "/store/order/ship");
        MockHttpServletResponse response = new MockHttpServletResponse();
        RuntimeException wrapped = new IllegalStateException("wrapper",
                new ServiceException(ResultCode.USER_AUTHORITY_ERROR));

        ResponseEntity<ResultMessage<Object>> entity = handler.runtimeExceptionHandler(request, wrapped, response);

        assertEquals(HttpStatus.FORBIDDEN, entity.getStatusCode());
        assertEquals(ResultCode.USER_AUTHORITY_ERROR.code(), entity.getBody().getCode());
    }

    /**
     * 兜底受检异常返回 HTTP 500。
     */
    @Test
    void checkedException_returnsInternalServerError500() {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/buyer/export");
        MockHttpServletResponse response = new MockHttpServletResponse();

        ResponseEntity<ResultMessage<Object>> entity = handler.exceptionHandler(
                request, new IOException("disk full"), response);

        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, entity.getStatusCode());
        assertEquals(ResultCode.ERROR.code(), entity.getBody().getCode());
    }

    /**
     * 已认证用户被 Spring Security 拒绝访问时，返回真实 HTTP 403 及 code=403，而非 HTTP 200 + code=401。
     */
    @Test
    void customAccessDeniedHandler_returnsHttp403() throws Exception {
        CustomAccessDeniedHandler deniedHandler = new CustomAccessDeniedHandler();
        MockHttpServletRequest request = new MockHttpServletRequest("DELETE", "/manager/system/user/1");
        MockHttpServletResponse response = new MockHttpServletResponse();

        deniedHandler.handle(request, response, new AccessDeniedException("denied"));

        assertEquals(403, response.getStatus());
        assertTrue(response.getContentAsString().contains("\"code\":403"));
        assertTrue(response.getContentAsString().contains("抱歉，您没有访问权限"));
    }
}
