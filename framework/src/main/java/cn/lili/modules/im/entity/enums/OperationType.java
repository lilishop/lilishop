package cn.lili.modules.im.entity.enums;

import io.swagger.v3.oas.annotations.media.Schema;

/**
 * IM WebSocket 客户端操作类型枚举。
 * 未通过握手头/子协议完成鉴权的连接必须先发送 {@link #AUTH} 帧完成认证，认证通过前拒绝所有其余业务操作。
 *
 * @author liushuai
 */
@Schema(description = "操作类型")
public enum OperationType {

    /** 首帧鉴权握手（context 携带 accessToken，仅允许在连接建立后发送） */
    AUTH,
    /** 心跳检测 */
    PING,
    /** 创建会话 */
    CREATE,
    /** 发送聊天消息 */
    MESSAGE,
    /** 拉取历史消息 */
    HISTORY,
    /** 标记会话已读 */
    READ,
    /** 查询未读消息 */
    UNREAD

}
