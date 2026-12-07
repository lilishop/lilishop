package cn.lili.common.exception;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.ResultMessage;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.validation.ConstraintViolationException;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.validation.BindException;
import org.springframework.validation.FieldError;
import org.springframework.web.bind.annotation.ExceptionHandler;
import org.springframework.web.bind.annotation.ResponseBody;
import org.springframework.web.bind.annotation.ResponseStatus;
import org.springframework.web.bind.annotation.RestControllerAdvice;
import org.springframework.web.method.annotation.MethodArgumentTypeMismatchException;

import java.util.List;
import java.util.stream.Collectors;

/**
 * 全局异常处理器。
 * <p>HTTP 状态码语义约定：
 * <ul>
 *     <li>业务异常 {@link ServiceException} 默认返回 400；未登录/令牌过期返回 401；无权限返回 403；触发限流（{@link ResultCode#LIMIT_ERROR}）返回 429；</li>
 *     <li>参数校验与类型转换异常返回 400；</li>
 *     <li>未预期的系统级 {@link RuntimeException} / {@link Exception} 返回 500，且不向客户端透出内部堆栈。</li>
 * </ul>
 *
 * @author Chopper
 */
@RestControllerAdvice
@Slf4j
public class GlobalControllerExceptionHandler {

    /**
     * 如果超过长度，则前后端交互体验不佳，使用默认错误消息
     */
    static Integer MAX_LENGTH = 200;

    /**
     * 处理自定义业务异常，按业务错误码映射对应的 HTTP 状态码。
     *
     * @param request  HTTP 请求
     * @param e        异常对象
     * @param response HTTP 响应
     * @return 包含业务错误体与语义化 HTTP 状态码的响应实体
     */
    @ExceptionHandler(ServiceException.class)
    public ResponseEntity<ResultMessage<Object>> handleServiceException(HttpServletRequest request, final Exception e, HttpServletResponse response) {

        if (e instanceof ServiceException serviceException) {
            return buildServiceExceptionResponse(request, serviceException);
        }

        log.error("全局异常[ServiceException]:", e);
        return ResponseEntity.status(HttpStatus.INTERNAL_SERVER_ERROR)
                .body(ResultUtil.error(ResultCode.ERROR));
    }

    /**
     * 请求参数类型转换失败
     * 例如 Integer 参数收到非数字内容，属于入参问题，返回参数异常
     * 只记录参数名与简要原因，避免打印完整堆栈刷满日志
     */
    @ExceptionHandler(MethodArgumentTypeMismatchException.class)
    @ResponseStatus(HttpStatus.BAD_REQUEST)
    @ResponseBody
    public ResultMessage<Object> argumentTypeMismatchExceptionHandler(HttpServletRequest request, final MethodArgumentTypeMismatchException e, HttpServletResponse response) {
        log.warn("请求参数类型不匹配，path:{}, param:{}", request != null ? request.getRequestURI() : "", e.getName());
        return ResultUtil.error(ResultCode.PARAMS_ERROR);
    }

    /**
     * 处理未捕获的运行时异常。
     * 若异常链中包装了 {@link ServiceException}，按业务异常规则返回对应 4xx 状态码；
     * 否则视为服务端未预期异常，记录完整错误堆栈并返回 HTTP 500。
     *
     * @param request  HTTP 请求
     * @param e        异常对象
     * @param response HTTP 响应
     * @return 响应实体
     */
    @ExceptionHandler(RuntimeException.class)
    public ResponseEntity<ResultMessage<Object>> runtimeExceptionHandler(HttpServletRequest request, final Exception e, HttpServletResponse response) {

        ServiceException serviceException = findServiceException(e);
        if (serviceException != null) {
            return buildServiceExceptionResponse(request, serviceException);
        }

        log.error("全局异常[RuntimeException]:", e);
        return ResponseEntity.status(HttpStatus.INTERNAL_SERVER_ERROR)
                .body(ResultUtil.error(ResultCode.ERROR));
    }

    /**
     * 处理兜底的受检异常，统一记录错误堆栈并返回 HTTP 500。
     *
     * @param request  HTTP 请求
     * @param e        异常对象
     * @param response HTTP 响应
     * @return 500 响应实体
     */
    @ExceptionHandler(Exception.class)
    public ResponseEntity<ResultMessage<Object>> exceptionHandler(HttpServletRequest request, final Exception e, HttpServletResponse response) {
        ServiceException serviceException = findServiceException(e);
        if (serviceException != null) {
            return buildServiceExceptionResponse(request, serviceException);
        }

        log.error("全局异常[Exception]:", e);
        return ResponseEntity.status(HttpStatus.INTERNAL_SERVER_ERROR)
                .body(ResultUtil.error(ResultCode.ERROR));
    }

    /**
     * bean校验未通过异常
     *
     * @see jakarta.validation.Valid
     * @see org.springframework.validation.Validator
     * @see org.springframework.validation.DataBinder
     */
    @ExceptionHandler(BindException.class)
    @ResponseStatus(HttpStatus.BAD_REQUEST)
    @ResponseBody
    public ResultMessage<Object> validExceptionHandler(HttpServletRequest request, final Exception e, HttpServletResponse response) {

        BindException exception = (BindException) e;
        List<FieldError> fieldErrors = exception.getBindingResult().getFieldErrors();
        // 错误消息处理
        try {
            if (!fieldErrors.isEmpty()) {
                return ResultUtil.error(ResultCode.PARAMS_ERROR.code(),
                        fieldErrors.stream()
                                // 获取每个对象的名称字段
                                .map(FieldError::getDefaultMessage)
                                .collect(Collectors.joining(", ")));
            }
            return ResultUtil.error(ResultCode.PARAMS_ERROR);
        } catch (Exception ex) {
            return ResultUtil.error(ResultCode.PARAMS_ERROR);
        }
    }

    /**
     * bean校验未通过异常
     *
     * @see jakarta.validation.Valid
     * @see org.springframework.validation.Validator
     * @see org.springframework.validation.DataBinder
     */
    @ExceptionHandler(ConstraintViolationException.class)
    @ResponseStatus(HttpStatus.BAD_REQUEST)
    @ResponseBody
    public ResultMessage<Object> constraintViolationExceptionHandler(HttpServletRequest request, final Exception e, HttpServletResponse response) {
        ConstraintViolationException exception = (ConstraintViolationException) e;
        return ResultUtil.error(ResultCode.PARAMS_ERROR.code(), exception.getMessage());
    }

    /**
     * 构造业务异常的统一响应体与 HTTP 状态码。
     *
     * @param request          HTTP 请求
     * @param serviceException 业务异常
     * @return 响应实体
     */
    private ResponseEntity<ResultMessage<Object>> buildServiceExceptionResponse(HttpServletRequest request,
                                                                                ServiceException serviceException) {
        ResultCode resultCode = serviceException.getResultCode() != null
                ? serviceException.getResultCode()
                : ResultCode.ERROR;
        Integer code = resultCode.code();
        String message = resultCode.message();
        if (message != null) {
            message = appendErrorMessage(message, serviceException.getMsg());
        }
        // ServiceException 均为预期内的业务异常，只记录单行 warn 日志，不打印堆栈；
        // 系统级异常由通用异常处理器记录 ERROR 全堆栈
        log.warn("业务异常[{}]:{} {}", code, message, request != null ? request.getRequestURI() : "");
        return ResponseEntity.status(resolveServiceExceptionStatus(resultCode))
                .body(ResultUtil.error(code, message));
    }

    /**
     * 将业务错误码映射为语义化的 HTTP 状态码。
     *
     * @param resultCode 业务错误码
     * @return HTTP 状态码（认证失败 401、无权访问 403、触发限流 429、其他业务异常 400）
     */
    private HttpStatus resolveServiceExceptionStatus(ResultCode resultCode) {
        if (resultCode == ResultCode.USER_NOT_LOGIN || resultCode == ResultCode.USER_AUTH_EXPIRED) {
            return HttpStatus.UNAUTHORIZED;
        }
        if (resultCode == ResultCode.USER_AUTHORITY_ERROR) {
            return HttpStatus.FORBIDDEN;
        }
        if (resultCode == ResultCode.LIMIT_ERROR) {
            return HttpStatus.TOO_MANY_REQUESTS;
        }
        return HttpStatus.BAD_REQUEST;
    }

    /**
     * 遍历异常链查找包装的业务异常。
     *
     * @param ex 顶层异常
     * @return 命中的 {@link ServiceException}，未找到时返回 {@code null}
     */
    private ServiceException findServiceException(Throwable ex) {
        while (ex != null) {
            if (ex instanceof ServiceException) {
                return (ServiceException) ex;
            }
            ex = ex.getCause();
        }
        return null;
    }

    /**
     * 拼接错误消息
     *
     * @param message       原始消息
     * @param appendMessage 需要拼接的消息
     * @return 拼接后的消息
     */
    private String appendErrorMessage(String message, String appendMessage) {
        if (CharSequenceUtil.isBlank(appendMessage)) {
            return message;
        }
        if (message.contains(appendMessage)) {
            return message;
        }
        if (appendMessage.contains(message)) {
            return appendMessage;
        }
        //忽略默认错误信息，如果有其他错误消息体就不再返回默认的错误消息
        if (message.equals(ResultCode.ERROR.message())) {
            return appendMessage;
        }
        if (appendMessage.equals(ResultCode.ERROR.message())) {
            return message;
        }
        return CharSequenceUtil.format("{}-{}", message, appendMessage);
    }
}
