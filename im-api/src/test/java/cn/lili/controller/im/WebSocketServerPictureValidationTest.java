package cn.lili.controller.im;

import cn.lili.cache.Cache;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.im.config.CustomSpringConfigurator;
import cn.lili.modules.im.entity.dos.ImMessage;
import cn.lili.modules.im.entity.enums.OperationType;
import cn.lili.modules.im.entity.enums.MessageTypeEnum;
import cn.lili.modules.im.entity.vo.MessageOperation;
import cn.lili.modules.im.service.ImImageService;
import cn.lili.modules.im.service.ImMessageService;
import cn.lili.modules.im.service.ImTalkService;
import cn.lili.common.utils.SnowFlake;
import jakarta.websocket.CloseReason;
import jakarta.websocket.RemoteEndpoint;
import jakarta.websocket.Session;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.test.util.ReflectionTestUtils;
import tools.jackson.databind.json.JsonMapper;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.*;

/**
 * WebSocket 客服图片消息发送校验与拦截单元测试
 *
 * @author Bulbasaur
 * @since 2026-11-11
 */
@ExtendWith(MockitoExtension.class)
class WebSocketServerPictureValidationTest {

    @Mock
    private ImMessageService imMessageService;

    @Mock
    private ImTalkService imTalkService;

    @Mock
    private ImImageService imImageService;

    @Mock
    private Cache cache;

    private WebSocketServer webSocketServer;

    private MockedStatic<UserContext> userContextMock;

    @BeforeAll
    static void initSnowflake() {
        SnowFlake.initialize(1, 1);
    }

    @BeforeEach
    void setUp() {
        webSocketServer = new WebSocketServer(imMessageService, imTalkService, imImageService, cache, JsonMapper.builder().build());
        userContextMock = mockStatic(UserContext.class);
    }

    @AfterEach
    void tearDown() {
        if (userContextMock != null) {
            userContextMock.close();
        }
    }

    @Test
    @DisplayName("图片消息校验失败-终止保存并不投递消息")
    void pictureMessageValidationFailsAbortsSave() {
        AuthUser authUser = new AuthUser();
        authUser.setId("user-1");
        authUser.setRole(UserEnums.MEMBER);

        userContextMock.when(() -> UserContext.getAuthUser(cache, "token-1")).thenReturn(authUser);

        MessageOperation op = new MessageOperation();
        op.setOperationType(OperationType.MESSAGE.name());
        op.setMessageType(MessageTypeEnum.PICTURE.name());
        op.setTalkId("1001");
        op.setFrom("user-1");
        op.setTo("store-1");
        op.setContext("https://external.com/unauthorized.png");

        doThrow(new ServiceException("图片未上传到当前会话"))
                .when(imImageService).validateMessage(eq(authUser), eq(op));

        ReflectionTestUtils.invokeMethod(webSocketServer, "operation", "token-1", op);

        verify(imImageService).validateMessage(authUser, op);
        verify(imMessageService, never()).save(any(ImMessage.class));
        verify(imTalkService, never()).updateLastTalkMessage(any(), any(), any(), any());
    }

    @Test
    @DisplayName("图片消息校验成功-正常保存并更新会话")
    void pictureMessageValidationSuccessSavesMessage() {
        AuthUser authUser = new AuthUser();
        authUser.setId("user-1");
        authUser.setRole(UserEnums.MEMBER);

        userContextMock.when(() -> UserContext.getAuthUser(cache, "token-1")).thenReturn(authUser);

        MessageOperation op = new MessageOperation();
        op.setOperationType(OperationType.MESSAGE.name());
        op.setMessageType(MessageTypeEnum.PICTURE.name());
        op.setTalkId("1001");
        op.setFrom("user-1");
        op.setTo("store-1");
        op.setContext("https://im-bucket.oss.com/valid.png");

        doNothing().when(imImageService).validateMessage(eq(authUser), eq(op));

        ReflectionTestUtils.invokeMethod(webSocketServer, "operation", "token-1", op);

        verify(imImageService).validateMessage(authUser, op);
        verify(imMessageService).save(any(ImMessage.class));
        verify(imTalkService).updateLastTalkMessage(eq("1001"), eq("https://im-bucket.oss.com/valid.png"), any(), eq(MessageTypeEnum.PICTURE.name()));
    }

    @Test
    @DisplayName("无效握手令牌建连、断开与未鉴权首帧操作均拒绝并关闭会话")
    void invalidToken_handlesOpenCloseAndOperationWithoutNpe() throws Exception {
        userContextMock.when(() -> UserContext.getAuthUser(cache, "bad-token")).thenReturn(null);

        Session handshakeSession = mockSessionWithProps(new HashMap<>(Map.of(
                CustomSpringConfigurator.HANDSHAKE_TOKEN_ATTR, "bad-token"
        )));
        webSocketServer.onOpen(handshakeSession);
        verify(handshakeSession).close(any(CloseReason.class));
        webSocketServer.onClose(handshakeSession);

        // 未完成 AUTH 首帧即直接发送 MESSAGE 必须关闭会话且不保存消息
        Session unauthSession = mockSessionWithProps(new HashMap<>());
        webSocketServer.onOpen(unauthSession);
        webSocketServer.onMessage("{\"operation_type\":\"MESSAGE\",\"talk_id\":\"1001\",\"to\":\"store-1\",\"context\":\"hello\"}", unauthSession);
        verify(unauthSession).close(any(CloseReason.class));
        verify(imMessageService, never()).save(any(ImMessage.class));
    }

    @Test
    @DisplayName("首帧 AUTH 鉴权通过后可正常收发消息，且异地登录旧会话关闭不得误删新会话")
    void firstFrameAuth_allowsSubsequentMessageAndProtectsNewSessionOnKick() throws Exception {
        AuthUser authUser = new AuthUser();
        authUser.setId("user-auth-1");
        authUser.setRole(UserEnums.MEMBER);
        userContextMock.when(() -> UserContext.getAuthUser(cache, "valid-token")).thenReturn(authUser);

        RemoteEndpoint.Basic remote1 = mock(RemoteEndpoint.Basic.class);
        Session session1 = mockSessionWithProps(new HashMap<>());
        when(session1.getBasicRemote()).thenReturn(remote1);

        webSocketServer.onOpen(session1);
        webSocketServer.onMessage("{\"operation_type\":\"AUTH\",\"context\":\"valid-token\"}", session1);

        ArgumentCaptor<String> ackCaptor = ArgumentCaptor.forClass(String.class);
        verify(remote1).sendText(ackCaptor.capture());
        assertThat(ackCaptor.getValue()).contains("AUTH_SUCCESS");

        // 认证通过后发送普通文本消息成功入库
        webSocketServer.onMessage("{\"operation_type\":\"MESSAGE\",\"message_type\":\"MESSAGE\",\"talk_id\":\"t-1\",\"to\":\"store-1\",\"context\":\"hi\"}", session1);
        verify(imMessageService).save(any(ImMessage.class));

        // 新设备登录挤下线旧设备：旧设备 onClose 不能移除新设备的在线映射
        RemoteEndpoint.Basic remote2 = mock(RemoteEndpoint.Basic.class);
        Session session2 = mockSessionWithProps(new HashMap<>());
        when(session2.getBasicRemote()).thenReturn(remote2);
        webSocketServer.onOpen(session2);
        webSocketServer.onMessage("{\"operation_type\":\"AUTH\",\"context\":\"valid-token\"}", session2);
        verify(session1).close();

        webSocketServer.onClose(session1);
        @SuppressWarnings("unchecked")
        Map<String, Session> pool = (Map<String, Session>) ReflectionTestUtils.getField(WebSocketServer.class, "sessionPools");
        assertThat(pool.get("user-auth-1")).isSameAs(session2);

        webSocketServer.onClose(session2);
        assertThat(pool.get("user-auth-1")).isNull();
    }

    @Test
    @DisplayName("握手配置器支持 accessToken/Bearer/Subprotocol 提取，且子协议协商不回显令牌")
    void configurator_extractsNonUrlTokensAndNeverEchoesTokenSubprotocol() {
        assertThat(CustomSpringConfigurator.extractHandshakeToken(Map.of("accessToken", List.of("tk-header"))))
                .isEqualTo("tk-header");
        assertThat(CustomSpringConfigurator.extractHandshakeToken(Map.of("Authorization", List.of("Bearer tk-bearer"))))
                .isEqualTo("tk-bearer");
        assertThat(CustomSpringConfigurator.extractHandshakeToken(
                Map.of("Sec-WebSocket-Protocol", List.of("lilishop-im, lilishop-auth.tk-sub"))))
                .isEqualTo("tk-sub");

        CustomSpringConfigurator configurator = new CustomSpringConfigurator();
        assertThat(configurator.getNegotiatedSubprotocol(List.of(), List.of("lilishop-im", "lilishop-auth.secret-jwt")))
                .isEqualTo("lilishop-im");
        assertThat(configurator.getNegotiatedSubprotocol(List.of(), List.of("lilishop-auth.secret-jwt")))
                .isEmpty();
    }

    /**
     * 构造带有可变用户属性 Map 的模拟 WebSocket 会话。
     *
     * @param props 会话属性集合
     * @return 模拟会话对象
     */
    private Session mockSessionWithProps(Map<String, Object> props) {
        Session session = mock(Session.class);
        lenient().when(session.getUserProperties()).thenReturn(props);
        lenient().when(session.getId()).thenReturn("ws-" + System.identityHashCode(session));
        return session;
    }
}
