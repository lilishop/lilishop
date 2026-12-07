package cn.lili.common.utils;

import lombok.extern.slf4j.Slf4j;

import jakarta.servlet.http.HttpServletRequest;
import java.net.InetAddress;
import java.net.UnknownHostException;

/**
 * IpUtils
 *
 * @author Chopper
 * @version v1.0
 * 2020-12-08 15:32
 */
@Slf4j
public class IpUtils {

    /**
     * 获取本机IP
     *
     * @return ip
     */
    public static String getLocalIp() {
        try {
            return InetAddress.getLocalHost().getHostAddress();
        } catch (UnknownHostException e) {
            log.error("获取本机IP错误",e);
            return null;
        }
    }

    /**
     * 获取客户端真实 IP 地址。
     * <p>安全边界：直接读取经由 Servlet 容器信任代理策略（{@code server.forward-headers-strategy: native}，即 Tomcat
     * {@code RemoteIpValve}）解析后的 {@link HttpServletRequest#getRemoteAddr()}，不再盲信客户端可任意伪造的
     * {@code X-Forwarded-For}、{@code Proxy-Client-IP}、{@code WL-Proxy-Client-IP} 等原始请求头，防止限流与审计日志被绕过。
     *
     * @param request HTTP 请求对象
     * @return 规范化后的客户端 IP；IPv6 本机回环统一转为 {@code 127.0.0.1}，请求或地址为空时返回 {@code unknown}
     */
    public static String getIpAddress(HttpServletRequest request) {
        if (request == null) {
            return "unknown";
        }
        String ip = request.getRemoteAddr();
        if (ip == null) {
            return "unknown";
        }
        ip = ip.trim();
        if (ip.isEmpty()) {
            return "unknown";
        }
        if ("0:0:0:0:0:0:0:1".equals(ip) || "::1".equals(ip) || "[::1]".equals(ip)) {
            return "127.0.0.1";
        }
        return ip;
    }


    public static void main(String[] args) {
        log.debug("本机IP：{}", IpUtils.getLocalIp());
    }
}
