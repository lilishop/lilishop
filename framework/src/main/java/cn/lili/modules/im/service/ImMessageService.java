package cn.lili.modules.im.service;

import cn.lili.modules.im.entity.dos.ImMessage;
import cn.lili.modules.im.entity.dto.MessageQueryParams;
import com.baomidou.mybatisplus.core.conditions.Wrapper;

import java.util.Collection;
import java.util.List;

/**
 * Im消息 业务层
 *
 * @author Chopper
 */
public interface ImMessageService {

    /**
     * 按主键查询消息
     *
     * @param id 消息ID
     * @return 消息记录
     */
    ImMessage getById(String id);

    /**
     * 保存消息
     *
     * @param imMessage 消息对象
     * @return 是否保存成功
     */
    boolean save(ImMessage imMessage);

    /**
     * 按主键更新消息
     *
     * @param imMessage 消息对象
     * @return 是否更新成功
     */
    boolean updateById(ImMessage imMessage);

    /**
     * 按主键集合批量查询消息
     *
     * @param ids 消息ID集合
     * @return 消息列表
     */
    List<ImMessage> listByIds(Collection<String> ids);

    /**
     * 按主键集合批量删除消息
     *
     * @param ids 消息ID集合
     * @return 是否删除成功
     */
    boolean removeByIds(Collection<String> ids);

    /**
     * 按条件统计消息数量
     *
     * @param queryWrapper 查询条件
     * @return 消息数量
     */
    long count(Wrapper<ImMessage> queryWrapper);

    /**
     * 阅读消息
     *
     * @param talkId 对话Id
     * @param accessToken 验证token
     */
    void read(String talkId, String accessToken);

    /**
     * 未读消息列表
     *
     * @param accessToken 验证token
     * @return 未读消息列表
     */
    List<ImMessage> unReadMessages(String accessToken);

    /**
     * 历史消息
     *
     * @param accessToken 验证token
     * @param to 接收人
     *
     * @return 历史消息列表
     */
    List<ImMessage> historyMessage(String accessToken, String to);

    /**
     * 是否有新消息
     * @param accessToken 验证token
     * @return
     */
    Boolean hasNewMessage(String accessToken);

    /**
     * 分页获取消息列表
     * @param messageQueryParams 查询条件
     * @return 消息列表
     */
    List<ImMessage> getList(MessageQueryParams messageQueryParams);

    /**
     * 获取所有未读消息
     * @return 未读数量
     */
    Long unreadMessageCount();

    /**
     * 清空所有未读消息
     */
    void cleanUnreadMessage();
}