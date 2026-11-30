package cn.lili.modules.message.serviceimpl;

import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.vo.PageVO;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.message.MessageSendCallbackBuilder;
import cn.lili.modules.message.entity.dos.Message;
import cn.lili.modules.message.entity.vos.MessageVO;
import cn.lili.modules.message.mapper.MessageMapper;
import cn.lili.modules.message.service.MessageService;
import cn.lili.mybatis.util.PageUtil;
import cn.lili.rocketmq.tags.OtherTagsEnum;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/**
 * 管理端发送消息内容业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:48 下午
 */
@Service
@RequiredArgsConstructor
public class MessageServiceImpl implements MessageService {

    /** 站内信正文存储层 */
    private final MessageMapper messageMapper;
    /** 消息队列发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;
    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    @Override
    public IPage<Message> getPage(MessageVO messageVO, PageVO pageVO) {
        return messageMapper.selectPage(PageUtil.initPage(pageVO), messageVO.lambdaQueryWrapper());
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean sendMessage(Message message) {
        //保存站内信信息
        messageMapper.insert(message);
        //发送站内信消息提醒
        String noticeSendDestination = messageTopicProperties.getNoticeTopic() + ":" + OtherTagsEnum.MESSAGE.name();
        liliMessageTemplate.asyncSend(noticeSendDestination, message, MessageSendCallbackBuilder.commonCallback());
        return true;
    }

    @Override
    public Boolean deleteMessage(String id) {
        //只有查询到此记录才真实删除，未找到记录则直接返回true即可
        Message message = messageMapper.selectById(id);
        if (message != null) {
            return messageMapper.deleteById(id) > 0;
        }
        return true;
    }
}
