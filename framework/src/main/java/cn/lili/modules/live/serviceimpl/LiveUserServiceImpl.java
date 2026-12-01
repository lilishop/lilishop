package cn.lili.modules.live.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.modules.live.entity.dos.LiveUser;
import cn.lili.modules.live.entity.dto.LiveUserSearchDTO;
import cn.lili.modules.live.mapper.LiveUserMapper;
import cn.lili.modules.live.service.LiveUserService;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * @author chc
 * @since 2022/6/2114:46
 */
@Service
@RequiredArgsConstructor
public class LiveUserServiceImpl implements LiveUserService {

    /** 直播间用户数据访问 */
    private final LiveUserMapper liveUserMapper;
    /** 缓存服务 */
    private final Cache cache;

    @Override
    public void editLiveUserMuteFlag(String liveUserid, Boolean muteFlag) {
        LiveUser liveUser = liveUserMapper.selectById(liveUserid);
        if (liveUser != null) {
            liveUser.setMuteFlag(true);
        }
        this.updateUser(liveUser);
    }


    @Override
    public void updateUser(LiveUser liveUser) {
        liveUserMapper.updateById(liveUser);
        setLiveUserCache(liveUser);
    }


    @Override
    public LiveUser queryLiveUserDetail(String liveRoomId, String userId) {
        LiveUser liveUser = (LiveUser) cache.get(CachePrefix.LIVE_USER_DETAIL.getPrefix() + liveRoomId + "_" + userId);
        if (liveUser == null) {
            liveUser = findFromDb(liveRoomId, userId);
            setLiveUserCache(liveUser);
        }
        return liveUser;
    }

    @Override
    public LiveUser getOrCreate(LiveUser liveUser) {
        LiveUser existing = findFromDb(liveUser.getLiveRoomId(), liveUser.getUserId());
        if (existing != null) {
            setLiveUserCache(existing);
            return existing;
        }
        try {
            liveUserMapper.insert(liveUser);
            setLiveUserCache(liveUser);
            return liveUser;
        } catch (DataIntegrityViolationException e) {
            existing = findFromDb(liveUser.getLiveRoomId(), liveUser.getUserId());
            if (existing != null) {
                setLiveUserCache(existing);
                return existing;
            }
            throw e;
        }
    }

    @Override
    public IPage<LiveUser> queryLiveUserList(LiveUserSearchDTO liveUserSearchDTO) {
        return liveUserMapper.selectPage(PageUtil.initPage(liveUserSearchDTO), liveUserSearchDTO.getQueryWrapper());
    }

    @Override
    public List<LiveUser> getLiveUserList(LiveUserSearchDTO liveUserSearchDTO) {
        return liveUserMapper.selectList(liveUserSearchDTO.getQueryWrapper());
    }

    @Override
    public Long queryLiveUserCount(String liveRoomId) {
        return liveUserMapper.selectCount(new LambdaQueryWrapper<LiveUser>().eq(LiveUser::getLiveRoomId, liveRoomId));
    }

    @Override
    public void addAmount(Order order) {
        LiveUser liveUser = queryLiveUserDetail(order.getLiveRoomId(), order.getMemberId());
        java.math.BigDecimal amount = liveUser.getAmount() == null ? order.getFlowPrice()
                : CurrencyUtil.addMoney(liveUser.getAmount(), order.getFlowPrice());
        liveUser.setAmount(amount);
        updateUser(liveUser);
    }

    @Override
    public void setUserWatchTime(String liveRoomId, String userId, String watchTime) {
        LiveUser liveUser = queryLiveUserDetail(liveRoomId, userId);
        liveUser.setWatchTime(watchTime);
        updateUser(liveUser);
    }

    /**
     * 直接从数据库查询直播间用户，避免缓存与并发创建导致的重复读。
     *
     * @param liveRoomId 直播间 ID
     * @param userId     用户 ID
     * @return 直播间用户记录，不存在时返回 null
     */
    private LiveUser findFromDb(String liveRoomId, String userId) {
        return liveUserMapper.selectOne(new LambdaQueryWrapper<LiveUser>()
                .eq(LiveUser::getLiveRoomId, liveRoomId)
                .eq(LiveUser::getUserId, userId)
                .orderByAsc(LiveUser::getCreateTime)
                .last("LIMIT 1"), false);
    }

    /**
     * 刷新直播间用户详情缓存（有效期 24 小时）。
     *
     * @param liveUser 直播间用户
     */
    private void setLiveUserCache(LiveUser liveUser) {
        if (liveUser == null) {
            return;
        }
        cache.remove(CachePrefix.LIVE_USER_DETAIL.getPrefix() + liveUser.getLiveRoomId() + "_" + liveUser.getUserId());
        cache.put(CachePrefix.LIVE_USER_DETAIL.getPrefix() + liveUser.getLiveRoomId() + "_" + liveUser.getUserId(), liveUser, 86400L);
    }
}
