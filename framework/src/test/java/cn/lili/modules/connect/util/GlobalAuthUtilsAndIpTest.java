package cn.lili.modules.connect.util;

import cn.lili.common.utils.IpUtils;
import cn.lili.modules.payment.kit.core.kit.IpKit;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockHttpServletRequest;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * 联合登录主机校验与客户端 IP 工具类回归测试，确保无硬编码公网 IP 残留。
 *
 * @author Bulbasaur
 * @since 2026-12-06
 */
class GlobalAuthUtilsAndIpTest {

    /**
     * 验证 isLocalHost 准确识别本机回环地址，不误判普通公网域名或历史遗留 IP
     */
    @Test
    @DisplayName("GlobalAuthUtils.isLocalHost 仅拦截本机回环地址")
    void globalAuthUtilsIsLocalHostChecksLoopbackOnly() {
        assertTrue(GlobalAuthUtils.isLocalHost(null));
        assertTrue(GlobalAuthUtils.isLocalHost(""));
        assertTrue(GlobalAuthUtils.isLocalHost("http://localhost:8888/callback"));
        assertTrue(GlobalAuthUtils.isLocalHost("https://127.0.0.1/callback"));
        assertTrue(GlobalAuthUtils.isLocalHost("http://127.0.1.1:8080/callback"));
        assertTrue(GlobalAuthUtils.isLocalHost("http://[::1]:8888/callback"));
        assertTrue(GlobalAuthUtils.isLocalHost("http://0.0.0.0:8888/callback"));

        assertFalse(GlobalAuthUtils.isLocalHost("https://api.pickmall.cn/buyer/passport/connect/callback"));
        assertFalse(GlobalAuthUtils.isLocalHost("https://106.124.130.167/callback"));
    }

    /**
     * 验证 IpUtils 将 IPv6 本机回环规范化为 127.0.0.1，而非历史硬编码公网 IP
     */
    @Test
    @DisplayName("IpUtils.getIpAddress 规范化 IPv6 回环为 127.0.0.1")
    void ipUtilsNormalizesIpv6Loopback() {
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.setRemoteAddr("0:0:0:0:0:0:0:1");
        assertEquals("127.0.0.1", IpUtils.getIpAddress(request));

        request.setRemoteAddr("::1");
        assertEquals("127.0.0.1", IpUtils.getIpAddress(request));
    }

    /**
     * 验证 IpKit 返回真实客户端 IP 而非写死的公网 IP
     */
    @Test
    @DisplayName("IpKit.getRealIp 返回真实请求 IP")
    void ipKitReturnsRealClientIp() {
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.addHeader("x-forwarded-for", "203.0.113.10, 10.0.0.1");
        assertEquals("203.0.113.10", IpKit.getRealIp(request));

        MockHttpServletRequest loopbackReq = new MockHttpServletRequest();
        loopbackReq.setRemoteAddr("0:0:0:0:0:0:0:1");
        assertEquals("127.0.0.1", IpKit.getRealIp(loopbackReq));
    }
}
