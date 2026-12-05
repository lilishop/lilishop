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
import jakarta.websocket.server.PathParam;
import jakarta.websocket.server.ServerEndpoint;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.context.annotation.Scope;
import org.springframework.stereotype.Component;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.util.concurrent.ConcurrentHashMap;

/**
 * @author liushuai
 */
@Component
@ServerEndpoint(value = "/lili/webSocket/{accessToken}", configurator = CustomSpringConfigurator.class)
@Scope("prototype")
@Slf4j
@RequiredArgsConstructor
public class WebSocketServer {
    /**
     * 在线人数 PS 注意，只能单节点，如果多节点部署需要自行寻找方案
     */
    private static ConcurrentHashMap<String, Session> sessionPools = new ConcurrentHashMap<>();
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
     * 建立连接（无效或已失效令牌直接关闭会话，避免空指针并拒绝注册在线会话）。
     *
     * @param accessToken 访问令牌
     * @param session     WebSocket 会话
     */
    @OnOpen
    public void onOpen(@PathParam("accessToken") String accessToken, Session session) {
        AuthUser authUser = UserContext.getAuthUser(cache, accessToken);
        String sessionId = resolveSessionId(authUser);
        if (authUser == null || StrUtil.isBlank(sessionId)) {
            log.warn("WebSocket 建连鉴权失败，拒绝连接");
            closeUnauthorizedSession(session, "未登录或token失效");
            return;
        }

        // 如果已有会话，则进行下线提醒。
        if (sessionPools.containsKey(sessionId)) {
            log.info("用户重复登陆，旧用户下线");
            Session oldSession = sessionPools.get(sessionId);
            sendMessage(oldSession,
                MessageVO.builder().messageResultType(MessageResultType.OFFLINE).result("用户异地登陆").build());
            try {
                oldSession.close();
            } catch (Exception e) {
                log.error("关闭旧会话异常", e);
            }
        }
        sessionPools.put(sessionId, session);
        log.info("用户建立连接，sessionId: {}", sessionId);
    }

    /**
     * 关闭连接
     *
     * @param accessToken 访问令牌
     */
    @OnClose
    public void onClose(@PathParam("accessToken") String accessToken) {
        AuthUser authUser = UserContext.getAuthUser(cache, accessToken);
        String sessionId = resolveSessionId(authUser);
        if (authUser == null || StrUtil.isBlank(sessionId)) {
            log.debug("WebSocket 关闭连接时令牌无效或已过期，忽略会话清理");
            return;
        }
        log.info("用户断开连接:{}", JSONUtil.toJsonStr(authUser));
        sessionPools.remove(sessionId);
    }

    /**
     * 发送消息
     *
     * @param accessToken 访问令牌
     * @param msg         消息 JSON 字符串
     */
    @OnMessage
    public void onMessage(@PathParam("accessToken") String accessToken, String msg) {
        log.info("发送消息：{}", msg);
        try {
            MessageOperation messageOperation = jsonMapper.readValue(msg, MessageOperation.class);
            operation(accessToken, messageOperation);
        } catch (Exception e) {
            log.error("消息解析失败: {}", msg, e);
        }
    }

    /**
     * socket exception
     *
     * @param session   WebSocket 会话
     * @param throwable 异常对象
     */
    @OnError
    public void onError(Session session, Throwable throwable) {
        String id = session != null ? session.getId() : "unknown";
        log.error("socket异常: {}", id, throwable);
    }

    /**
     * 执行 IM 消息操作指令。
     *
     * @param accessToken      访问令牌
     * @param messageOperation 消息操作指令
     */
    private void operation(String accessToken, MessageOperation messageOperation) {
        if (messageOperation == null || messageOperation.getOperationType() == null) {
            log.warn("WebSocket 收到空操作指令，已忽略");
            return;
        }
        AuthUser authUser = UserContext.getAuthUser(cache, accessToken);
        if (authUser == null) {
            log.warn("WebSocket 收到无效或已失效令牌的操作请求，已忽略");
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
                            new MessageVO(MessageResultType.SYSTEM_TIPS, java.util.Map.of(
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
