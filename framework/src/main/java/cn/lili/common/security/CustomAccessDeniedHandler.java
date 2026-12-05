package cn.lili.common.security;


import cn.lili.common.utils.ResponseUtil;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import org.springframework.security.access.AccessDeniedException;
import org.springframework.security.web.access.AccessDeniedHandler;
import org.springframework.stereotype.Component;

/**
 * 自定义拒绝访问响应处理器，已认证但无权限时返回 HTTP 403。
 *
 * @author Chopper
 */
@Component
public class CustomAccessDeniedHandler implements AccessDeniedHandler {

    @Override
    public void handle(HttpServletRequest request, HttpServletResponse response, AccessDeniedException accessDeniedException) {
        ResponseUtil.output(response, HttpServletResponse.SC_FORBIDDEN,
                ResponseUtil.resultMap(false, HttpServletResponse.SC_FORBIDDEN, "抱歉，您没有访问权限"));
    }

}
