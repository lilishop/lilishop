package cn.lili.modules.im.config;

import cn.hutool.core.util.StrUtil;
import jakarta.websocket.HandshakeResponse;
import jakarta.websocket.server.HandshakeRequest;
import jakarta.websocket.server.ServerEndpointConfig;
import org.springframework.beans.BeansException;
import org.springframework.beans.factory.BeanFactory;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ApplicationContextAware;

import java.util.List;
import java.util.Map;

/**
 * WebSocket Spring Bean 实例化与握手鉴权信息提取配置器。
 * 在握手阶段从非 URL 载体（accessToken 请求头、Authorization Bearer 请求头或 Sec-WebSocket-Protocol 子协议）
 * 提取可选令牌写入当前会话属性，避免敏感令牌出现在 URL 路径或查询串并落入代理日志；
 * 若客户端采用首帧 AUTH 握手方式，此处不阻断建连，交由 WebSocketServer 在建连后严格校验。
 *
 * @author liushuai
 */
public class CustomSpringConfigurator extends ServerEndpointConfig.Configurator implements ApplicationContextAware {

    /** 握手阶段提取的临时访问令牌会话属性键（建连读取后立即移除） */
    public static final String HANDSHAKE_TOKEN_ATTR = "lili.ws.handshakeToken";
    /** 标准业务子协议名称（用于响应头协商，避免将携带令牌的子协议原样回显） */
    public static final String SUBPROTOCOL_IM = "lilishop-im";
    /** 携带访问令牌的子协议前缀（客户端可传 ["lilishop-im", "lilishop-auth.<token>"]） */
    public static final String SUBPROTOCOL_AUTH_PREFIX = "lilishop-auth.";

    private static volatile BeanFactory context;

    @Override
    public <T> T getEndpointInstance(Class<T> clazz) throws InstantiationException {
        return context.getBean(clazz);
    }

    @Override
    public void setApplicationContext(ApplicationContext applicationContext) throws BeansException {
        CustomSpringConfigurator.context = applicationContext;
    }

    /**
     * 协商 WebSocket 子协议：当客户端在子协议列表中声明标准业务协议 {@link #SUBPROTOCOL_IM} 时仅回显该协议名，
     * 防止包含访问令牌的 {@code lilishop-auth.<token>} 被回显到响应头。
     *
     * @param supported 服务端声明支持的子协议
     * @param requested 客户端请求的子协议列表
     * @return 协商选中的子协议名，未匹配时返回空字符串
     */
    @Override
    public String getNegotiatedSubprotocol(List<String> supported, List<String> requested) {
        if (requested != null) {
            for (String protocol : requested) {
                if (SUBPROTOCOL_IM.equals(protocol)) {
                    return SUBPROTOCOL_IM;
                }
            }
        }
        return "";
    }

    /**
     * 在 WebSocket HTTP Upgrade 握手阶段提取非 URL 的访问令牌（支持 Header 与 Subprotocol），写入当前会话属性。
     *
     * @param sec      当前握手对应的端点配置
     * @param request  HTTP 握手请求
     * @param response HTTP 握手响应
     */
    @Override
    public void modifyHandshake(ServerEndpointConfig sec, HandshakeRequest request, HandshakeResponse response) {
        if (sec == null || request == null) {
            return;
        }
        // 清理同端点历史残留属性，防止容器复用 userProperties 导致跨连接串号
        sec.getUserProperties().remove(HANDSHAKE_TOKEN_ATTR);
        String token = extractHandshakeToken(request.getHeaders());
        if (StrUtil.isNotBlank(token)) {
            sec.getUserProperties().put(HANDSHAKE_TOKEN_ATTR, token);
        }
    }

    /**
     * 按优先级从握手请求头提取访问令牌：
     * 1) accessToken 头（微信小程序 / App / 服务端客户端）；
     * 2) Authorization: Bearer &lt;token&gt; 头；
     * 3) Sec-WebSocket-Protocol 中的 lilishop-auth.&lt;token&gt; 子协议项。
     *
     * @param headers 握手 HTTP 请求头映射（大小写不敏感匹配）
     * @return 提取到的访问令牌；未提供时返回 {@code null}
     */
    public static String extractHandshakeToken(Map<String, List<String>> headers) {
        if (headers == null || headers.isEmpty()) {
            return null;
        }
        String directToken = findFirstHeaderValue(headers, "accessToken");
        if (StrUtil.isNotBlank(directToken)) {
            return directToken.trim();
        }
        String authorization = findFirstHeaderValue(headers, "Authorization");
        if (StrUtil.isNotBlank(authorization)) {
            String trimmed = authorization.trim();
            if (trimmed.regionMatches(true, 0, "Bearer ", 0, 7)) {
                String bearer = trimmed.substring(7).trim();
                if (StrUtil.isNotBlank(bearer)) {
                    return bearer;
                }
            }
        }
        String protocols = findFirstHeaderValue(headers, "Sec-WebSocket-Protocol");
        if (StrUtil.isNotBlank(protocols)) {
            for (String item : protocols.split(",")) {
                String candidate = item.trim();
                if (candidate.startsWith(SUBPROTOCOL_AUTH_PREFIX)) {
                    String subToken = candidate.substring(SUBPROTOCOL_AUTH_PREFIX.length()).trim();
                    if (StrUtil.isNotBlank(subToken)) {
                        return subToken;
                    }
                }
            }
        }
        return null;
    }

    /**
     * 大小写不敏感地获取指定请求头的首个非空值。
     *
     * @param headers    请求头映射
     * @param headerName 目标请求头名称
     * @return 首个非空值，未找到时返回 {@code null}
     */
    private static String findFirstHeaderValue(Map<String, List<String>> headers, String headerName) {
        for (Map.Entry<String, List<String>> entry : headers.entrySet()) {
            if (entry.getKey() != null && entry.getKey().equalsIgnoreCase(headerName) && entry.getValue() != null) {
                for (String value : entry.getValue()) {
                    if (StrUtil.isNotBlank(value)) {
                        return value;
                    }
                }
            }
        }
        return null;
    }
}
