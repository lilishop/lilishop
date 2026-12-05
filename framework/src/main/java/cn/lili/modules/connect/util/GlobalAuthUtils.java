package cn.lili.modules.connect.util;

import cn.lili.common.utils.StringUtils;

import java.net.URI;
import java.net.URLDecoder;
import java.net.URLEncoder;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.Locale;
import java.util.Map;

/**
 * 第三方联合登录通用 URL 编解码、参数解析与回调地址校验工具类
 *
 * @author yadong.zhang (yadong.zhang0415(a)gmail.com)
 * @since 1.0.0
 */
public class GlobalAuthUtils {
    private static final Charset DEFAULT_ENCODING = StandardCharsets.UTF_8;

    /**
     * 对 URL 参数值执行 RFC 3986 风格 UTF-8 编码
     *
     * @param value 待编码字符串
     * @return 编码后的字符串；入参为 {@code null} 时返回空串
     */
    public static String urlEncode(String value) {
        if (value == null) {
            return "";
        }
        String encoded = URLEncoder.encode(value, DEFAULT_ENCODING);
        return encoded.replace("+", "%20").replace("*", "%2A").replace("~", "%7E").replace("/", "%2F");
    }

    /**
     * 对 URL 参数值执行 UTF-8 解码
     *
     * @param value 待解码字符串
     * @return 解码后的字符串；入参为 {@code null} 时返回空串
     */
    public static String urlDecode(String value) {
        if (value == null) {
            return "";
        }
        return URLDecoder.decode(value, DEFAULT_ENCODING);
    }

    /**
     * 将查询串（{@code key=value&key2=value2}）解析为键值 Map
     *
     * @param accessTokenStr 待解析字符串
     * @return 解析结果 Map；入参为空或无键值对时返回空 Map
     */
    public static Map<String, String> parseStringToMap(String accessTokenStr) {
        Map<String, String> res = new HashMap<>(6);
        if (StringUtils.isEmpty(accessTokenStr)) {
            return res;
        }
        if (accessTokenStr.contains("&")) {
            String[] fields = accessTokenStr.split("&");
            for (String field : fields) {
                if (field.contains("=")) {
                    String[] keyValue = field.split("=", 2);
                    res.put(urlDecode(keyValue[0]), keyValue.length == 2 ? urlDecode(keyValue[1]) : null);
                }
            }
        }
        return res;
    }

    /**
     * 判断地址是否为 HTTP 协议
     *
     * @param url 待校验地址
     * @return {@code true} 表示以 {@code http://} 开头
     */
    public static boolean isHttpProtocol(String url) {
        if (StringUtils.isEmpty(url)) {
            return false;
        }
        return url.startsWith("http://");
    }

    /**
     * 判断地址是否为 HTTPS 协议
     *
     * @param url 待校验地址
     * @return {@code true} 表示以 {@code https://} 开头
     */
    public static boolean isHttpsProtocol(String url) {
        if (StringUtils.isEmpty(url)) {
            return false;
        }
        return url.startsWith("https://");
    }

    /**
     * 判断回调地址是否指向本机回环或未指定主机（如 localhost、127.0.0.0/8、::1、0.0.0.0）
     *
     * @param url 待校验回调地址
     * @return {@code true} 表示为空或本机地址
     */
    public static boolean isLocalHost(String url) {
        if (StringUtils.isEmpty(url)) {
            return true;
        }
        String trimmed = url.trim();
        try {
            URI uri = URI.create(trimmed);
            String host = uri.getHost();
            if (StringUtils.isNotEmpty(host)) {
                return isLoopbackHost(host);
            }
        } catch (IllegalArgumentException ignored) {
            // 非法 URI 退回文本匹配兜底
        }
        String lower = trimmed.toLowerCase(Locale.ROOT);
        return lower.contains("localhost")
                || lower.contains("127.0.0.1")
                || lower.contains("[::1]")
                || lower.contains("0.0.0.0");
    }

    /**
     * 判断解析出的主机名是否属于本机回环地址
     *
     * @param host 主机名（可能包含 IPv6 方括号）
     * @return {@code true} 表示本机地址
     */
    private static boolean isLoopbackHost(String host) {
        String normalized = host.toLowerCase(Locale.ROOT);
        if (normalized.startsWith("[") && normalized.endsWith("]")) {
            normalized = normalized.substring(1, normalized.length() - 1);
        }
        return "localhost".equals(normalized)
                || normalized.endsWith(".localhost")
                || normalized.startsWith("127.")
                || "0.0.0.0".equals(normalized)
                || "::1".equals(normalized)
                || "0:0:0:0:0:0:0:1".equals(normalized);
    }
}
