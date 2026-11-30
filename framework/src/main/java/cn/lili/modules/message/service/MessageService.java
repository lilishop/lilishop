package cn.lili.modules.message.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.message.entity.dos.Message;
import cn.lili.modules.message.entity.vos.MessageVO;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * 管理端发送消息内容业务层
 *
 * @author Chopper
 * @since 2020/11/17 3:48 下午
 */
public interface MessageService {

    /**
     * 多条件分页获取
     *
     * @param messageVO 消息VO
     * @param pageVO    分页参数
     * @return 消息分页
     */
    IPage<Message> getPage(MessageVO messageVO, PageVO pageVO);

    /**
     * 发送站内信
     *
     * @param message 站内信
     * @return 操作状态
     */
    Boolean sendMessage(Message message);

    /**
     * 删除站内信
     *
     * @param id 站内信id
     * @return 操作状态
     */
    Boolean deleteMessage(String id);

}
