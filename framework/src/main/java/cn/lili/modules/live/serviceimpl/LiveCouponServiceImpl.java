package cn.lili.modules.live.serviceimpl;

import cn.hutool.json.JSONUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.modules.live.entity.dos.LiveCoupon;
import cn.lili.modules.live.mapper.LiveCouponMapper;
import cn.lili.modules.live.service.LiveCouponService;
import cn.lili.modules.live.support.LiveCouponReadSupport;
import cn.lili.modules.live.util.MqttUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * @author chc
 * @since 2022/6/2114:46
 */
@Service
@RequiredArgsConstructor
public class LiveCouponServiceImpl implements LiveCouponService {

    /** 直播优惠券 MQTT 主题前缀 */
    private static final String COUPON = "coupon/";

    /** 直播优惠券数据访问 */
    private final LiveCouponMapper liveCouponMapper;
    /** 缓存服务 */
    private final Cache cache;
    /** MQTT 消息推送工具 */
    private final MqttUtil mqttUtil;
    /** 直播优惠券只读查询支撑 */
    private final LiveCouponReadSupport couponReads;

    @Override
    public LiveCoupon getById(String id) {
        return liveCouponMapper.selectById(id);
    }

    @Override
    public void saveBatchLiveCoupon(List<LiveCoupon> liveCouponList) {
        //先清空，再保存
        deleteByLiveRoomId(liveCouponList.get(0).getLiveRoomId());
        liveCouponMapper.insert(liveCouponList);
        sendLiveCouponMessage(liveCouponList.get(0).getLiveRoomId(), liveCouponList);

    }

    @Override
    public List<LiveCoupon> liveCouponList(String liveRoomId) {
        return liveCouponMapper.selectList(new LambdaQueryWrapper<LiveCoupon>().eq(LiveCoupon::getLiveRoomId, liveRoomId));
    }

    @Override
    public void deleteByLiveRoomId(String liveRoomId) {
        liveCouponMapper.delete(new LambdaQueryWrapper<LiveCoupon>().eq(LiveCoupon::getLiveRoomId, liveRoomId));
    }

    @Override
    public List<LiveCoupon> getByCache(String liveId) {
        Object object = cache.get(CachePrefix.LIVE_COUPON_LIST.getPrefix() + liveId);
        if (object != null) {
            return (List<LiveCoupon>) object;
        } else {
            List<LiveCoupon> liveCouponList = liveCouponList(liveId);
            setCache(liveId, liveCouponList);
            return liveCouponList;
        }
    }

    @Override
    public boolean setRecommend(String id) {
        LiveCoupon liveCoupon = liveCouponMapper.selectById(id);
        // 取消所有商品的推荐状态
        LambdaUpdateWrapper<LiveCoupon> clearRecommend = new LambdaUpdateWrapper<>();
        clearRecommend.eq(LiveCoupon::getLiveRoomId, liveCoupon.getLiveRoomId()).eq(LiveCoupon::getRecommend, true);
        clearRecommend.set(LiveCoupon::getRecommend, false);
        liveCouponMapper.update(null, clearRecommend);
        // 设置当前商品为推荐
        liveCoupon.setRecommend(true);
        return updateAndSendMqtt(liveCoupon);
    }

    @Override
    public boolean cancelRecommend(String id) {
        LiveCoupon liveCoupon = liveCouponMapper.selectById(id);
        liveCoupon.setRecommend(false);
        return updateAndSendMqtt(liveCoupon);
    }

    @Override
    public boolean removeLiveCoupon(List<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return false;
        }
        return liveCouponMapper.deleteByIds(ids) > 0;
    }

    @Override
    public LiveCoupon getByLiveRoomIdAndCouponId(String liveRoomId, String couponId) {
        return couponReads.getByLiveRoomIdAndCouponId(liveRoomId, couponId);
    }

    /**
     * 写入直播间优惠券列表缓存。
     *
     * @param liveId         直播间 ID
     * @param liveCouponList 直播优惠券列表
     */
    public void setCache(String liveId, List<LiveCoupon> liveCouponList) {
        cache.put(CachePrefix.LIVE_COUPON_LIST.getPrefix() + liveId, liveCouponList);
    }

    /**
     * 刷新直播间优惠券缓存并通过 MQTT 推送最新列表。
     *
     * @param liveRoomId     直播间 ID
     * @param liveCouponList 待推送的直播优惠券列表，为空时重新查库
     */
    void sendLiveCouponMessage(String liveRoomId, List<LiveCoupon> liveCouponList) {
        if (liveCouponList == null) {
            liveCouponList = liveCouponList(liveRoomId);
        }

        cache.put(CachePrefix.LIVE_COUPON_LIST.getPrefix() + liveRoomId, liveCouponList, 86400L);

        String jsonStr = JSONUtil.toJsonStr(liveCouponList);
        mqttUtil.sendSensorData(COUPON + liveRoomId, jsonStr);
    }

    /**
     * 更新直播优惠券并推送最新 MQTT 消息。
     *
     * @param liveCoupon 直播优惠券实体
     * @return 是否更新成功
     */
    private boolean updateAndSendMqtt(LiveCoupon liveCoupon) {
        boolean update = liveCouponMapper.updateById(liveCoupon) > 0;
        sendLiveCouponMessage(liveCoupon.getLiveRoomId(), null);
        return update;
    }
}
