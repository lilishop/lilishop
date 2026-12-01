package cn.lili.modules.live.serviceimpl;

import cn.lili.modules.live.entity.dos.LiveMessage;
import cn.lili.modules.live.entity.dto.LiveMessageSearchDTO;
import cn.lili.modules.live.mapper.LiveMessageMapper;
import cn.lili.modules.live.service.LiveMessageService;
import cn.lili.modules.live.util.TencentLiveUtil;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * @author chc
 * @since 2022/6/2114:46
 */
@Service
@RequiredArgsConstructor
public class LiveMessageServiceImpl implements LiveMessageService {

    /** 直播消息数据访问 */
    private final LiveMessageMapper liveMessageMapper;
    /** 腾讯云直播工具 */
    private final TencentLiveUtil tencentLiveUtil;

    @Override
    public LiveMessage getById(String id) {
        return liveMessageMapper.selectById(id);
    }

    @Override
    public boolean save(LiveMessage entity) {
        return liveMessageMapper.insert(entity) > 0;
    }

    @Override
    public boolean updateById(LiveMessage entity) {
        return liveMessageMapper.updateById(entity) > 0;
    }

    @Override
    public IPage<LiveMessage> queryMessagePage(LiveMessageSearchDTO liveMessageSearchDTO) {
        return liveMessageMapper.selectPage(PageUtil.initPage(liveMessageSearchDTO), liveMessageSearchDTO.getQueryWrapper());
    }

    @Override
    public boolean removeByUserId(String liveId, String userId) {
        tencentLiveUtil.removeUserAllMessage(userId, liveId);
        return liveMessageMapper.delete(new QueryWrapper<LiveMessage>().eq("live_room_id", liveId).eq("user_id", userId)) > 0;

    }
}
