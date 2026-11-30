package cn.lili.modules.message.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.message.entity.dos.StoreMessage;
import cn.lili.modules.message.entity.vos.StoreMessageQueryVO;
import cn.lili.modules.message.mapper.StoreMessageMapper;
import cn.lili.modules.message.service.StoreMessageService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 消息发送业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:48 下午
 */
@Service
@RequiredArgsConstructor
public class StoreMessageServiceImpl implements StoreMessageService {

    /** 店铺站内信存储层 */
    private final StoreMessageMapper storeMessageMapper;

    @Override
    public StoreMessage getById(String id) {
        return storeMessageMapper.selectById(id);
    }

    @Override
    public boolean update(Wrapper<StoreMessage> updateWrapper) {
        return storeMessageMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public boolean deleteByMessageId(String messageId) {
        StoreMessage storeMessage = storeMessageMapper.selectById(messageId);
        if (storeMessage != null) {
            return storeMessageMapper.deleteById(messageId) > 0;
        }
        return false;
    }

    @Override
    public IPage<StoreMessage> getPage(StoreMessageQueryVO storeMessageQueryVO, PageVO pageVO) {
        QueryWrapper<StoreMessage> queryWrapper = new QueryWrapper<>();
        //消息id查询
        if (CharSequenceUtil.isNotEmpty(storeMessageQueryVO.getMessageId())) {
            queryWrapper.eq("message_id", storeMessageQueryVO.getMessageId());
        }
        //商家id
        if (CharSequenceUtil.isNotEmpty(storeMessageQueryVO.getStoreId())) {
            queryWrapper.eq("store_id", storeMessageQueryVO.getStoreId());
        }
        //状态查询
        if (storeMessageQueryVO.getStatus() != null) {
            queryWrapper.eq("status", storeMessageQueryVO.getStatus());
        }
        queryWrapper.orderByDesc("status");
        return storeMessageMapper.queryByParams(PageUtil.initPage(pageVO), queryWrapper);
    }

    @Override
    public boolean save(List<StoreMessage> messages) {
        if (messages == null || messages.isEmpty()) {
            return true;
        }
        for (StoreMessage message : messages) {
            storeMessageMapper.insert(message);
        }
        return true;
    }

    @Override
    public boolean editStatus(String status, String id) {
        StoreMessage storeMessage = storeMessageMapper.selectById(id);
        if (storeMessage != null) {
            //校验权限
            if (!storeMessage.getStoreId().equals(UserContext.requireCurrentStoreId())) {
                throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR.message());
            }
            storeMessage.setStatus(status);
            return storeMessageMapper.updateById(storeMessage) > 0;
        }
        return false;
    }
}
