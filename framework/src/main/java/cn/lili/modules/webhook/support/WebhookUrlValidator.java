package cn.lili.modules.webhook.support;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.webhook.config.WebhookProperties;
import org.springframework.stereotype.Component;

import java.net.Inet4Address;
import java.net.Inet6Address;
import java.net.InetAddress;
import java.net.URI;
import java.net.URISyntaxException;
import java.net.UnknownHostException;
import java.util.Locale;

/**
 * Webhook 目标地址安全校验器（防 SSRF）。
 * <p>
 * 在端点保存与每次实际投递前均执行校验（抵御 DNS Rebinding）：
 * 仅允许 {@code http}/{@code https}，拒绝内嵌认证信息，并在 {@code allowPrivateAddresses=false} 时
 * 拒绝解析结果中包含回环、内网 RFC1918、链路本地/云元数据（如 {@code 169.254.169.254}）、CGNAT 及 IPv6 ULA 地址。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Component
public class WebhookUrlValidator {

    /**
     * 主机名 DNS 解析函数接口（便于测试离线注入解析结果）。
     *
     * @author Bulbasaur
     * @since 2026-12-05
     */
    @FunctionalInterface
    public interface HostResolver {
        /**
         * 解析主机名对应的全部 IP 地址。
         *
         * @param host 主机名或 IP 字面量
         * @return 解析得到的地址数组
         * @throws UnknownHostException 主机无法解析时抛出
         */
        InetAddress[] resolveAll(String host) throws UnknownHostException;
    }

    /** Webhook 全局配置 */
    private final WebhookProperties properties;
    /** DNS 解析器 */
    private HostResolver hostResolver = InetAddress::getAllByName;

    /**
     * 使用系统默认 DNS 解析器构造校验器（单构造器供 Spring 自动注入）。
     *
     * @param properties Webhook 全局配置
     */
    public WebhookUrlValidator(WebhookProperties properties) {
        this.properties = properties != null ? properties : new WebhookProperties();
    }

    /**
     * 构造带自定义 DNS 解析器的校验器实例，供单元测试隔离网络环境使用。
     *
     * @param properties   Webhook 全局配置
     * @param hostResolver 自定义 DNS 解析器
     * @return 校验器实例
     */
    static WebhookUrlValidator forTest(WebhookProperties properties, HostResolver hostResolver) {
        WebhookUrlValidator validator = new WebhookUrlValidator(properties);
        validator.hostResolver = hostResolver;
        return validator;
    }

    /**
     * 校验 Webhook 回调地址格式与 SSRF 安全性，不合规时抛出 {@link ServiceException}。
     *
     * @param rawUrl 目标回调 URL
     * @return 解析后的合法 {@link URI}
     */
    public URI validate(String rawUrl) {
        if (CharSequenceUtil.isBlank(rawUrl)) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 回调 URL 不能为空");
        }
        URI uri;
        try {
            uri = new URI(rawUrl.trim());
        } catch (URISyntaxException e) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 回调 URL 格式无效");
        }

        String scheme = uri.getScheme() == null ? "" : uri.getScheme().toLowerCase(Locale.ROOT);
        if (!"http".equals(scheme) && !"https".equals(scheme)) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 回调 URL 仅支持 http 或 https 协议");
        }
        if (CharSequenceUtil.isNotBlank(uri.getUserInfo())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 回调 URL 不允许内嵌用户名或密码");
        }
        String host = uri.getHost();
        if (CharSequenceUtil.isBlank(host)) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 回调 URL 缺少有效主机名");
        }

        if (properties.isAllowPrivateAddresses()) {
            return uri;
        }

        InetAddress[] addresses;
        try {
            addresses = hostResolver.resolveAll(host);
        } catch (UnknownHostException e) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 回调域名无法解析: " + host);
        }
        if (addresses == null || addresses.length == 0) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "Webhook 回调域名未解析到有效地址: " + host);
        }

        for (InetAddress address : addresses) {
            if (isDisallowedAddress(address)) {
                throw new ServiceException(ResultCode.PARAMS_ERROR,
                        "禁止向内网、回环或云元数据地址发送 Webhook: " + host);
            }
        }
        return uri;
    }

    /**
     * 判断 IP 地址是否属于禁止访问的回环、私网、链路本地、云元数据、多播或保留网段。
     *
     * @param address 待检查的 IP 地址
     * @return {@code true} 表示必须拒绝
     */
    private boolean isDisallowedAddress(InetAddress address) {
        if (address == null) {
            return true;
        }
        if (address.isAnyLocalAddress()
                || address.isLoopbackAddress()
                || address.isLinkLocalAddress()
                || address.isSiteLocalAddress()
                || address.isMulticastAddress()) {
            return true;
        }
        if (address instanceof Inet4Address) {
            byte[] bytes = address.getAddress();
            int b0 = bytes[0] & 0xFF;
            int b1 = bytes[1] & 0xFF;
            // 0.0.0.0/8 本网络保留段
            if (b0 == 0) {
                return true;
            }
            // 100.64.0.0/10 运营商级 NAT（CGNAT，常见云内网/容器内网）
            if (b0 == 100 && b1 >= 64 && b1 <= 127) {
                return true;
            }
            // 198.18.0.0/15 基准测试保留段
            if (b0 == 198 && (b1 == 18 || b1 == 19)) {
                return true;
            }
            // 240.0.0.0/4 保留与广播地址
            if (b0 >= 240) {
                return true;
            }
        } else if (address instanceof Inet6Address) {
            byte[] bytes = address.getAddress();
            int firstByte = bytes[0] & 0xFF;
            // fc00::/7 IPv6 Unique Local Address (ULA)
            if ((firstByte & 0xFE) == 0xFC) {
                return true;
            }
        }
        return false;
    }
}
