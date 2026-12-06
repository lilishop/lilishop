package cn.lili.modules.im.entity.enums;

import io.swagger.v3.oas.annotations.media.Schema;

/**
 * IM WebSocket 服务端推送消息类型枚举。
 *
 * @author liushuai
 */
@Schema(description = "返回消息类型")
public enum MessageResultType {

    /** 首帧或握手鉴权通过确认 */
    AUTH_SUCCESS,
    /** 好友列表 */
    FRIENDS,
    /** 新增好友 */
    ADD_FRIENDS,
    /** 聊天消息 */
    MESSAGE,
    /** 已读回执 */
    READ_MESSAGE,
    /** 未读消息列表 */
    UN_READ,
    /** 历史消息列表 */
    HISTORY,
    /** 系统提示（如消息校验拦截反馈） */
    SYSTEM_TIPS,
    /** 异地登录挤下线通知 */
    OFFLINE

}
