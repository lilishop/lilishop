package cn.lili.modules.payment.kit.core.kit;
//
//Source code recreated from a .class file by IntelliJ IDEA
//(powered by Fernflower decompiler)
//
import cn.lili.common.utils.IpUtils;
import jakarta.servlet.http.HttpServletRequest;

/**
 * 支付模块客户端 IP 工具类，统一复用 {@link IpUtils#getIpAddress(HttpServletRequest)} 防止原始代理头伪造。
 *
 * @author
 */
public class IpKit {
    public IpKit() {
    }

    /**
     * 获取可用于第三方支付下单场景的客户端真实 IP 地址。
     * 微信支付 V3 等接口要求 {@code payer_client_ip} 为合法 IP 文本，因此缺失时兜底返回 {@code 127.0.0.1}。
     *
     * @param request HTTP 请求对象
     * @return 真实客户端 IP，无法识别时返回 {@code 127.0.0.1}
     */
    public static String getRealIp(HttpServletRequest request) {
        String ip = IpUtils.getIpAddress(request);
        return (ip == null || ip.isBlank() || "unknown".equals(ip)) ? "127.0.0.1" : ip;
    }
}
