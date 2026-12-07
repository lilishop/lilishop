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
     * 验证 IpUtils 将 IPv6 本机回环规范化为 127.0.0.1，且空请求返回 unknown
     */
    @Test
    @DisplayName("IpUtils.getIpAddress 规范化 IPv6 回环并安全处理空请求")
    void ipUtilsNormalizesIpv6Loopback() {
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.setRemoteAddr("0:0:0:0:0:0:0:1");
        assertEquals("127.0.0.1", IpUtils.getIpAddress(request));

        request.setRemoteAddr("::1");
        assertEquals("127.0.0.1", IpUtils.getIpAddress(request));

        request.setRemoteAddr("[::1]");
        assertEquals("127.0.0.1", IpUtils.getIpAddress(request));

        assertEquals("unknown", IpUtils.getIpAddress(null));
    }

    /**
     * 验证 IpUtils 与 IpKit 忽略客户端伪造的 X-Forwarded-For 等原始代理头，仅信任容器解析后的 remoteAddr
     */
    @Test
    @DisplayName("IpUtils 与 IpKit 忽略未受信任的伪造代理头")
    void ipUtilsAndIpKitIgnoreSpoofedForwardHeaders() {
        MockHttpServletRequest request = new MockHttpServletRequest();
        request.setRemoteAddr("198.51.100.77");
        request.addHeader("X-Forwarded-For", "1.2.3.4, 10.0.0.1");
        request.addHeader("Proxy-Client-IP", "5.6.7.8");
        request.addHeader("WL-Proxy-Client-IP", "9.10.11.12");
        request.addHeader("HTTP_CLIENT_IP", "13.14.15.16");
        request.addHeader("HTTP_X_FORWARDED_FOR", "17.18.19.20");

        assertEquals("198.51.100.77", IpUtils.getIpAddress(request));
        assertEquals("198.51.100.77", IpKit.getRealIp(request));
    }

    /**
     * 验证 IpKit 返回合法 IP 文本（回环规范化、空请求兜底 127.0.0.1 以满足微信支付 V3 校验）
     */
    @Test
    @DisplayName("IpKit.getRealIp 规范化回环并在缺失时兜底 127.0.0.1")
    void ipKitReturnsRealClientIp() {
        MockHttpServletRequest loopbackReq = new MockHttpServletRequest();
        loopbackReq.setRemoteAddr("0:0:0:0:0:0:0:1");
        assertEquals("127.0.0.1", IpKit.getRealIp(loopbackReq));

        MockHttpServletRequest blankReq = new MockHttpServletRequest();
        blankReq.setRemoteAddr("   ");
        assertEquals("127.0.0.1", IpKit.getRealIp(blankReq));
        assertEquals("127.0.0.1", IpKit.getRealIp(null));
    }
}
