package cn.lili.modules.message.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.message.entity.dos.NoticeMessage;
import cn.lili.modules.message.entity.dto.MessageTemplateAggregateDTO;
import cn.lili.modules.message.entity.dto.NoticeMessageDTO;
import cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Map;

/**
 * 通知类消息模板业务层
 *
 * @author Bulbasaur
 * @since 2020/12/8 9:47
 */
public interface NoticeMessageService {

    /**
     * 根据 ID 查询消息模板
     *
     * @param id 模板 ID
     * @return 消息模板，不存在时返回 null
     */
    NoticeMessage getById(String id);

    /**
     * 根据 ID 更新消息模板
     *
     * @param noticeMessage 消息模板实体
     * @return 是否更新成功
     */
    boolean updateById(NoticeMessage noticeMessage);

    /**
     * 按条件查询单条消息模板
     *
     * @param queryWrapper 查询条件
     * @param throwEx      命中多条时是否抛出异常
     * @return 消息模板，不存在时返回 null
     */
    NoticeMessage getOne(Wrapper<NoticeMessage> queryWrapper, boolean throwEx);

    /**
     * 多条件分页获取
     *
     * @param pageVO 分页数据
     * @param type   类型
     * @return 通知类消息模板分页
     */
    IPage<NoticeMessage> getMessageTemplate(PageVO pageVO, String type);

    /**
     * 根据模板编码获取消息模板信息
     *
     * @param noticeMessageDTO 站内信消息
     */
    void noticeMessage(NoticeMessageDTO noticeMessageDTO);

    /**
     * 在调用方事务内直接向指定店铺发送站内信（如缺货登记商户提醒）。
     *
     * @param businessKey 业务凭据，不能为空
     * @param storeId     所属店铺ID，不能为空
     * @param storeName   店铺名称
     * @param node        商户通知节点（须以 STORE_ 开头）
     * @param parameters  模板变量参数，正文渲染时自动做 HTML 转义
     */
    void storeNotice(String businessKey, String storeId, String storeName,
                     NoticeMessageNodeEnum node, Map<String, String> parameters);

    /**
     * 获取聚合后的多渠道消息模板分页列表（站内信 + 短信 + 公众号 + 小程序）
     *
     * @param pageVO 分页参数
     * @param type   模板类型 (MEMBER / STORE / PLATFORM)
     * @return 聚合模板分页
     */
    IPage<MessageTemplateAggregateDTO> getMessageTemplateAggregatePage(PageVO pageVO, String type);

    /**
     * 更新指定渠道的开关状态
     *
     * @param id      NoticeMessage 主键 ID
     * @param channel 渠道标识 (NOTICE / SMS / WECHAT_OA / WECHAT_MP)
     * @param status  目标状态 (OPEN / CLOSE)
     * @return 是否更新成功
     */
    boolean updateChannelSwitch(String id, String channel, String status);

    /**
     * 更新站内信模板标题、内容与开关
     *
     * @param id      NoticeMessage 主键 ID
     * @param title   通知标题
     * @param content 通知内容
     * @param status  开关状态
     * @return 是否更新成功
     */
    boolean updateNoticeTemplate(String id, String title, String content, String status);

    /**
     * 更新短信模板编码与开关
     *
     * @param id              NoticeMessage 主键 ID
     * @param smsTemplateCode 短信服务商模板编码
     * @param status          开关状态
     * @return 是否更新成功
     */
    boolean updateSmsTemplate(String id, String smsTemplateCode, String status);

    /**
     * 更新微信公众号模板编码与开关
     *
     * @param id     NoticeMessage 主键 ID
     * @param code   公众号模板 ID
     * @param enable 是否开启
     * @return 是否更新成功
     */
    boolean updateWechatOaTemplate(String id, String code, Boolean enable);

    /**
     * 更新微信小程序订阅消息模板编码与开关
     *
     * @param id     NoticeMessage 主键 ID
     * @param code   小程序订阅消息模板 ID
     * @param enable 是否开启
     * @return 是否更新成功
     */
    boolean updateWechatMpTemplate(String id, String code, Boolean enable);

}
