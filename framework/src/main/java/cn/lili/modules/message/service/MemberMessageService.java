package cn.lili.modules.message.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.message.entity.dos.MemberMessage;
import cn.lili.modules.message.entity.vos.MemberMessageQueryVO;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;

/**
 * 客户消息发送业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:44 下午
 */
public interface MemberMessageService {

    /**
     * 根据 ID 查询客户站内信
     *
     * @param id 站内信 ID
     * @return 客户站内信，不存在时返回 null
     */
    MemberMessage getById(String id);

    /**
     * 保存单条客户站内信
     *
     * @param memberMessage 客户站内信
     * @return 是否保存成功
     */
    boolean save(MemberMessage memberMessage);

    /**
     * 客户消息查询接口
     *
     * @param memberMessageQueryVO 客户查询条件
     * @param pageVO               分页条件
     * @return 客户消息分页
     */
    IPage<MemberMessage> getPage(MemberMessageQueryVO memberMessageQueryVO, PageVO pageVO);

    /**
     * 修改客户消息状态
     *
     * @param status    状态
     * @param messageId 消息id
     * @return 操作状态
     */
    Boolean editStatus(String status, String messageId);

    /**
     * 删除消息
     *
     * @param messageId 消息id
     * @return 操作状态
     */
    Boolean deleteMessage(String messageId);

    /**
     * 保存消息信息
     *
     * @param messages 消息
     * @return 操作状态
     */
    boolean save(List<MemberMessage> messages);
}
