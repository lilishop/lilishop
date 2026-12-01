package cn.lili.modules.live.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.live.entity.dos.LiveBlock;
import cn.lili.modules.live.entity.dos.LiveRoom;
import cn.lili.modules.live.mapper.LiveBlockMapper;
import cn.lili.modules.live.service.LiveBlockService;
import cn.lili.modules.live.service.LiveRoomService;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.service.MemberService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * @author chc
 * @since 2022/6/2114:46
 */
@Service
@RequiredArgsConstructor
public class LiveBlockServiceImpl implements LiveBlockService {

    /** 直播拉黑数据访问 */
    private final LiveBlockMapper liveBlockMapper;
    /** 会员服务 */
    private final MemberService memberService;
    /** 直播间服务 */
    private final LiveRoomService liveRoomService;

    @Override
    public List<LiveBlock> liveBlockList() {
        String storeId = UserContext.requireCurrentStoreId();
        List<LiveBlock> liveBlocks = liveBlockMapper.selectList(new LambdaQueryWrapper<LiveBlock>().eq(LiveBlock::getStoreId, storeId));
        return liveBlocks;
    }

    @Override
    public IPage<LiveBlock> liveBlockPage(PageVO page) {
        String storeId = UserContext.requireCurrentStoreId();
        IPage<LiveBlock> liveBlockPage = liveBlockMapper.selectPage(PageUtil.initPage(page), new LambdaQueryWrapper<LiveBlock>().eq(LiveBlock::getStoreId, storeId));
        return liveBlockPage;
    }


    @Override
    public void blockUser(String memberId, String liveRoomId, String reason) {
        Member member = memberService.getById(memberId);
        if (member == null) {
            throw new ServiceException(ResultCode.USER_NOT_EXIST);
        }
        LiveRoom liveRoom = liveRoomService.getById(liveRoomId);
        if (liveRoom == null) {
            throw new ServiceException(ResultCode.LIVE_ROOM_NOT_EXIST);
        }
        LiveBlock liveBlock = new LiveBlock();
        liveBlock.setUserId(memberId);
        liveBlock.setUserName(member.getNickName());
        liveBlock.setUserAvatar(member.getFace());
        liveBlock.setLiveRoomId(liveRoomId);
        liveBlock.setStoreId(liveRoom.getStoreId());
        liveBlock.setStoreName(liveRoom.getStoreName());
        liveBlock.setReason(reason);
        liveBlockMapper.insert(liveBlock);
    }

    @Override
    public void unblockUser(String userId, String liveRoomId) {
        LiveRoom liveRoom = liveRoomService.getById(liveRoomId);
        if (liveRoom == null) {
            throw new ServiceException(ResultCode.LIVE_ROOM_NOT_EXIST);
        }
        liveBlockMapper.delete(new LambdaQueryWrapper<LiveBlock>().eq(LiveBlock::getUserId, userId).eq(LiveBlock::getStoreId, liveRoom.getStoreId()));
    }
}
