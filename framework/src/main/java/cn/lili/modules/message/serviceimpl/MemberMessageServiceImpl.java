package cn.lili.modules.message.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.utils.StringUtils;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.message.entity.dos.MemberMessage;
import cn.lili.modules.message.entity.vos.MemberMessageQueryVO;
import cn.lili.modules.message.mapper.MemberMessageMapper;
import cn.lili.modules.message.service.MemberMessageService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 客户接收消息业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:48 下午
 */
@Service
@RequiredArgsConstructor
public class MemberMessageServiceImpl implements MemberMessageService {

    /** 客户站内信存储层 */
    private final MemberMessageMapper memberMessageMapper;

    @Override
    public MemberMessage getById(String id) {
        return memberMessageMapper.selectById(id);
    }

    @Override
    public boolean save(MemberMessage memberMessage) {
        return memberMessageMapper.insert(memberMessage) > 0;
    }

    @Override
    public IPage<MemberMessage> getPage(MemberMessageQueryVO memberMessageQueryVO, PageVO pageVO) {
        QueryWrapper<MemberMessage> queryWrapper = new QueryWrapper<>();
        //消息id
        queryWrapper.eq(StringUtils.isNotEmpty(memberMessageQueryVO.getMessageId()), "message_id", memberMessageQueryVO.getMessageId());
        //消息标题
        queryWrapper.like(StringUtils.isNotEmpty(memberMessageQueryVO.getTitle()), "title", memberMessageQueryVO.getTitle());
        //客户id
        queryWrapper.eq(StringUtils.isNotEmpty(memberMessageQueryVO.getMemberId()), "member_id", memberMessageQueryVO.getMemberId());
        //消息状态
        queryWrapper.eq(StringUtils.isNotEmpty(memberMessageQueryVO.getStatus()), "status", memberMessageQueryVO.getStatus());
        //倒序
        queryWrapper.orderByDesc("create_time");
        //构建查询
        return memberMessageMapper.selectPage(PageUtil.initPage(pageVO), queryWrapper);
    }

    @Override
    public Boolean editStatus(String status, String messageId) {
        //查询消息是否存在
        MemberMessage memberMessage = memberMessageMapper.selectById(messageId);
        if (memberMessage != null) {
            AuthUser currentUser = UserContext.getCurrentUser();
            if (currentUser != null && UserEnums.MEMBER.equals(currentUser.getRole())) {
                if (!currentUser.getId().equals(memberMessage.getMemberId())) {
                    throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
                }
            }
            memberMessage.setStatus(status);
            //执行修改
            return memberMessageMapper.updateById(memberMessage) > 0;
        }
        return false;
    }

    @Override
    public Boolean deleteMessage(String messageId) {
        //查询消息是否存在
        MemberMessage memberMessage = memberMessageMapper.selectById(messageId);
        if (memberMessage != null) {
            AuthUser currentUser = UserContext.getCurrentUser();
            if (currentUser != null && UserEnums.MEMBER.equals(currentUser.getRole())) {
                if (!currentUser.getId().equals(memberMessage.getMemberId())) {
                    throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
                }
            }
            //执行删除
            return memberMessageMapper.deleteById(memberMessage) > 0;
        }
        return false;
    }

    @Override
    public boolean save(List<MemberMessage> messages) {
        if (messages == null || messages.isEmpty()) {
            return true;
        }
        for (MemberMessage message : messages) {
            memberMessageMapper.insert(message);
        }
        return true;
    }
}
