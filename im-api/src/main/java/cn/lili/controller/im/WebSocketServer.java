package cn.lili.controller.im;

import cn.hutool.core.util.StrUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.cache.Cache;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.im.config.CustomSpringConfigurator;
import cn.lili.modules.im.entity.dos.ImMessage;
import cn.lili.modules.im.entity.enums.MessageResultType;
import cn.lili.modules.im.entity.enums.MessageTypeEnum;
import cn.lili.modules.im.entity.enums.OperationType;
import cn.lili.modules.im.entity.vo.MessageOperation;
import cn.lili.modules.im.entity.vo.MessageVO;
import cn.lili.modules.im.service.ImImageService;
import cn.lili.modules.im.service.ImMessageService;
import cn.lili.modules.im.service.ImTalkService;
import jakarta.websocket.CloseReason;
import jakarta.websocket.OnClose;
import jakarta.websocket.OnError;
import jakarta.websocket.OnMessage;
import jakarta.websocket.OnOpen;
import jakarta.websocket.Session;
import jakarta.websocket.server.ServerEndpoint;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.context.annotation.Scope;
import org.springframework.stereotype.Component;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.TimeUnit;

/**
 * IM WebSocket 实时通讯端点。
 * 鉴权安全规则：
 * 1) 不再接收 URL 路径或查询串中的 accessToken，避免令牌落入 Nginx/代理访问日志与浏览器历史；
 * 2) 支持握手阶段通过 accessToken / Authorization 头或 Sec-WebSocket-Protocol 子协议认证，
 *    也支持建连后 5 秒内发送首帧 {@code {"operation_type":"AUTH","context":"<accessToken>"}} 认证；
 * 3) 认证完成前拒绝并关闭任何非 AUTH 帧，超期未认证自动断开；AUTH 帧内容永不打印到应用日志；
 * 4) 断连清理采用原子 {@code remove(sessionId, session)}，避免异地登录踢下线旧会话时误删新会话。
 *
 * @author liushuai
 */
@Component
@ServerEndpoint(value = "/lili/webSocket", configurator = CustomSpringConfigurator.class)
@Scope("prototype")
@Slf4j
@RequiredArgsConstructor
public class WebSocketServer {

    /** 已鉴权访问令牌在 Session 属性中的键 */
    private static final String ATTR_ACCESS_TOKEN = "lili.ws.accessToken";
    /** 已鉴权会话标识（商家取 storeId，其余取用户 id）在 Session 属性中的键 */
    private static final String ATTR_SESSION_ID = "lili.ws.sessionId";
    /** 待认证超时任务句柄在 Session 属性中的键 */
    private static final String ATTR_AUTH_TIMEOUT = "lili.ws.authTimeout";
    /** 首帧 AUTH 握手超时秒数（防未认证空连接占满文件描述符） */
    private static final long AUTH_HANDSHAKE_TIMEOUT_SECONDS = 5L;

    /** 在线会话池（单节点内存映射；多实例需结合 Redis Pub/Sub 路由） */
    private static final ConcurrentHashMap<String, Session> sessionPools = new ConcurrentHashMap<>();
    /** 首帧鉴权超时守护线程池 */
    private static final ScheduledExecutorService AUTH_TIMEOUT_EXECUTOR =
        Executors.newSingleThreadScheduledExecutor(r -> {
            Thread thread = new Thread(r, "lili-im-ws-auth-timeout");
            thread.setDaemon(true);
            return thread;
        });

    /** IM 消息服务 */
    private final ImMessageService imMessageService;
    /** IM 会话服务 */
    private final ImTalkService imTalkService;
    /** IM 图片处理服务 */
    private final ImImageService imImageService;
    /** 缓存服务 */
    private final Cache cache;
    /** JSON 序列化器 */
    private final JsonMapper jsonMapper;

    /**
     * 建立 WebSocket 连接：若握手头/子协议已提供令牌则立即校验注册，否则启动首帧 AUTH 超时倒计时。
     *
     * @param session WebSocket 会话
     */
    @OnOpen
    public void onOpen(Session session) {
        if (session == null) {
            return;
        }
        Map<String, Object> props = session.getUserProperties();
        Object rawHandshakeToken = props != null ? props.remove(CustomSpringConfigurator.HANDSHAKE_TOKEN_ATTR) : null;
        if (rawHandshakeToken instanceof String handshakeToken && StrUtil.isNotBlank(handshakeToken)) {
            authenticateSession(session, handshakeToken, false);
            return;
        }
        scheduleAuthTimeout(session);
    }

    /**
     * 关闭连接并清理当前会话对应的在线映射（仅当映射值仍为当前 session 时移除，防止误删新设备会话）。
     *
     * @param session WebSocket 会话
     */
    @OnClose
    public void onClose(Session session) {
        if (session == null) {
            return;
        }
        cancelAuthTimeout(session);
        Map<String, Object> props = session.getUserProperties();
        Object rawSessionId = props != null ? props.get(ATTR_SESSION_ID) : null;
        if (rawSessionId instanceof String sessionId && StrUtil.isNotBlank(sessionId)) {
            boolean removed = sessionPools.remove(sessionId, session);
            if (removed) {
                log.info("用户断开连接，sessionId: {}", sessionId);
            }
        }
    }

    /**
     * 接收客户端消息帧：
     * - 未认证会话仅允许发送 {@link OperationType#AUTH} 帧（且不打印令牌原文），其余操作立即关闭连接；
     * - 已认证会话从会话属性读取令牌并执行业务指令，同时复核令牌有效性。
     *
     * @param msg     消息 JSON 字符串
     * @param session WebSocket 会话
     */
    @OnMessage
    public void onMessage(String msg, Session session) {
        if (session == null) {
            return;
        }
        MessageOperation messageOperation;
        try {
            messageOperation = jsonMapper.readValue(msg, MessageOperation.class);
        } catch (Exception e) {
            if (!isAuthenticated(session)) {
                log.warn("WebSocket 未认证连接发送非法首帧，已拒绝并关闭");
                closeUnauthorizedSession(session, "未鉴权连接，拒绝操作");
                return;
            }
            log.error("WebSocket 消息解析失败", e);
            return;
        }

        if (messageOperation == null || messageOperation.getOperationType() == null) {
            if (!isAuthenticated(session)) {
                log.warn("WebSocket 未认证连接发送空操作帧，已拒绝并关闭");
                closeUnauthorizedSession(session, "未鉴权连接，拒绝操作");
                return;
            }
            log.warn("WebSocket 收到空操作指令，已忽略");
            return;
        }

        if (messageOperation.getOperationType() == OperationType.AUTH) {
            // 严禁记录 AUTH 帧中的 accessToken 原文
            log.debug("WebSocket 收到首帧鉴权请求，wsId: {}", session.getId());
            authenticateSession(session, messageOperation.getContext(), true);
            return;
        }

        String accessToken = getAuthenticatedToken(session);
        if (StrUtil.isBlank(accessToken)) {
            log.warn("WebSocket 未完成鉴权握手即发送 {} 指令，已关闭连接", messageOperation.getOperationType());
            closeUnauthorizedSession(session, "未鉴权连接，拒绝操作");
            return;
        }

        log.debug("WebSocket 收到业务指令: {}, talkId: {}", messageOperation.getOperationType(), messageOperation.getTalkId());
        operation(accessToken, messageOperation, session);
    }

    /**
     * 处理 WebSocket 传输异常并取消可能残留的待认证定时器。
     *
     * @param session   WebSocket 会话
     * @param throwable 异常对象
     */
    @OnError
    public void onError(Session session, Throwable throwable) {
        cancelAuthTimeout(session);
        String id = session != null ? session.getId() : "unknown";
        log.error("socket异常: {}", id, throwable);
    }

    /**
     * 校验访问令牌并完成会话认证注册；若同账号已有旧在线会话则通知下线并关闭旧连接。
     *
     * @param session         WebSocket 会话
     * @param accessToken     待校验访问令牌
     * @param sendAuthAck     是否向客户端回发 AUTH_SUCCESS 确认帧
     */
    private void authenticateSession(Session session, String accessToken, boolean sendAuthAck) {
        cancelAuthTimeout(session);
        AuthUser authUser = StrUtil.isNotBlank(accessToken) ? UserContext.getAuthUser(cache, accessToken.trim()) : null;
        String sessionId = resolveSessionId(authUser);
        if (authUser == null || StrUtil.isBlank(sessionId)) {
            log.warn("WebSocket 建连鉴权失败，拒绝连接");
            closeUnauthorizedSession(session, "未登录或token失效");
            return;
        }

        String normalizedToken = accessToken.trim();
        Map<String, Object> props = session.getUserProperties();
        if (props != null) {
            props.put(ATTR_ACCESS_TOKEN, normalizedToken);
            props.put(ATTR_SESSION_ID, sessionId);
        }

        Session oldSession = sessionPools.put(sessionId, session);
        if (oldSession != null && oldSession != session) {
            log.info("用户重复登陆，旧用户下线，sessionId: {}", sessionId);
            sendMessage(oldSession,
                MessageVO.builder().messageResultType(MessageResultType.OFFLINE).result("用户异地登陆").build());
            try {
                oldSession.close();
            } catch (Exception e) {
                log.error("关闭旧会话异常", e);
            }
        }

        if (sendAuthAck) {
            sendMessage(session, MessageVO.builder().messageResultType(MessageResultType.AUTH_SUCCESS).result("ok").build());
        }
        log.info("用户建立连接，sessionId: {}", sessionId);
    }

    /**
     * 为尚未通过握手头认证的会话注册首帧 AUTH 超时保护，超时仍未认证则主动断开。
     *
     * @param session WebSocket 会话
     */
    private void scheduleAuthTimeout(Session session) {
        Map<String, Object> props = session.getUserProperties();
        if (props == null) {
            return;
        }
        ScheduledFuture<?> future = AUTH_TIMEOUT_EXECUTOR.schedule(() -> {
            if (!isAuthenticated(session)) {
                log.warn("WebSocket 首帧鉴权超时，主动关闭未认证连接，wsId: {}", session.getId());
                closeUnauthorizedSession(session, "鉴权超时");
            }
        }, AUTH_HANDSHAKE_TIMEOUT_SECONDS, TimeUnit.SECONDS);
        props.put(ATTR_AUTH_TIMEOUT, future);
    }

    /**
     * 取消当前会话挂起的首帧鉴权超时任务。
     *
     * @param session WebSocket 会话
     */
    private void cancelAuthTimeout(Session session) {
        if (session == null || session.getUserProperties() == null) {
            return;
        }
        Object task = session.getUserProperties().remove(ATTR_AUTH_TIMEOUT);
        if (task instanceof ScheduledFuture<?> future) {
            future.cancel(false);
        }
    }

    /**
     * 判断当前会话是否已完成鉴权绑定。
     *
     * @param session WebSocket 会话
     * @return 已绑定有效访问令牌返回 {@code true}
     */
    private boolean isAuthenticated(Session session) {
        return StrUtil.isNotBlank(getAuthenticatedToken(session));
    }

    /**
     * 获取当前会话已绑定的访问令牌。
     *
     * @param session WebSocket 会话
     * @return 已绑定的访问令牌；未认证时返回 {@code null}
     */
    private String getAuthenticatedToken(Session session) {
        if (session == null || session.getUserProperties() == null) {
            return null;
        }
        Object token = session.getUserProperties().get(ATTR_ACCESS_TOKEN);
        return token instanceof String value ? value : null;
    }

    /**
     * 执行 IM 消息操作指令（兼容无 Session 参数的测试调用入口）。
     *
     * @param accessToken      访问令牌
     * @param messageOperation 消息操作指令
     */
    private void operation(String accessToken, MessageOperation messageOperation) {
        operation(accessToken, messageOperation, null);
    }

    /**
     * 执行 IM 消息操作指令；若长连接期间令牌已过期或被注销，立即拒绝操作并主动关闭会话。
     *
     * @param accessToken      访问令牌
     * @param messageOperation 消息操作指令
     * @param session          当前 WebSocket 会话（可为 {@code null}）
     */
    private void operation(String accessToken, MessageOperation messageOperation, Session session) {
        if (messageOperation == null || messageOperation.getOperationType() == null) {
            log.warn("WebSocket 收到空操作指令，已忽略");
            return;
        }
        AuthUser authUser = UserContext.getAuthUser(cache, accessToken);
        if (authUser == null) {
            log.warn("WebSocket 收到无效或已失效令牌的操作请求，已拒绝");
            closeUnauthorizedSession(session, "未登录或token失效");
            return;
        }
        switch (messageOperation.getOperationType()) {
            case PING:
                break;
            case MESSAGE:
                // 强制发送方为当前登录主体，防止客户端在消息体中篡改发送人
                String senderId = resolveSessionId(authUser);
                if (StrUtil.isBlank(senderId)) {
                    log.warn("WebSocket 当前登录主体缺少有效发送方标识，已忽略消息");
                    return;
                }
                messageOperation.setFrom(senderId);
                // 图片正文只允许引用当前登录账号上传到当前店铺会话的凭据，禁止伪造发送方及任意外链。
                if (messageOperation.getMessageType() == MessageTypeEnum.PICTURE) {
                    try {
                        imImageService.validateMessage(authUser, messageOperation);
                    } catch (cn.lili.common.exception.ServiceException e) {
                        sendMessage(senderId,
                            new MessageVO(MessageResultType.SYSTEM_TIPS, Map.of(
                                "message", e.getMessage(), "pictureUrl", StrUtil.nullToEmpty(messageOperation.getContext()),
                                "talkId", StrUtil.nullToEmpty(messageOperation.getTalkId()))));
                        return;
                    }
                }
                // 保存消息
                ImMessage imMessage = new ImMessage(messageOperation);
                imMessageService.save(imMessage);
                // 修改最后消息信息
                imTalkService.updateLastTalkMessage(messageOperation.getTalkId(), messageOperation.getContext(),
                    imMessage.getCreateTime(), imMessage.getMessageType() == null ? null : imMessage.getMessageType().name());
                // 发送消息
                sendMessage(messageOperation.getTo(), new MessageVO(MessageResultType.MESSAGE, imMessage));
                break;
            case READ:
                if (StrUtil.isNotEmpty(messageOperation.getContext())) {
                    imMessageService.read(messageOperation.getTalkId(), accessToken);
                }
                break;
            case UNREAD:
                sendMessage(authUser.getId(),
                    new MessageVO(MessageResultType.UN_READ, imMessageService.unReadMessages(accessToken)));
                break;
            case HISTORY:
                sendMessage(authUser.getId(), new MessageVO(MessageResultType.HISTORY,
                    imMessageService.historyMessage(accessToken, messageOperation.getTo())));
                break;
            default:
                break;
        }
    }

    /**
     * 解析当前认证主体对应的会话标识（商家取 storeId，其余取用户 id）。
     *
     * @param authUser 认证用户
     * @return 会话标识；未认证时返回 {@code null}
     */
    private String resolveSessionId(AuthUser authUser) {
        if (authUser == null) {
            return null;
        }
        return UserEnums.STORE.equals(authUser.getRole()) ? authUser.getStoreId() : authUser.getId();
    }

    /**
     * 关闭未通过鉴权的 WebSocket 会话。
     *
     * @param session WebSocket 会话
     * @param reason  关闭原因
     */
    private void closeUnauthorizedSession(Session session, String reason) {
        if (session == null) {
            return;
        }
        cancelAuthTimeout(session);
        try {
            session.close(new CloseReason(CloseReason.CloseCodes.VIOLATED_POLICY, reason));
        } catch (IOException e) {
            log.warn("关闭未鉴权 WebSocket 会话异常", e);
        }
    }

    /**
     * 发送消息
     *
     * @param sessionId sessionId
     * @param message   消息对象
     */
    private void sendMessage(String sessionId, MessageVO message) {
        if (StrUtil.isBlank(sessionId)) {
            return;
        }
        Session session = sessionPools.get(sessionId);
        sendMessage(session, message);
    }

    /**
     * 发送消息
     *
     * @param session 会话
     * @param message 消息对象
     */
    private void sendMessage(Session session, MessageVO message) {
        if (session != null) {
            try {
                session.getBasicRemote().sendText(JSONUtil.toJsonStr(message));
            } catch (Exception e) {
                log.error("发送消息异常", e);
            }
        }
    }
}
