package cn.lili.modules.live.serviceimpl;

import cn.hutool.core.bean.BeanUtil;
import cn.hutool.core.util.ObjectUtil;
import cn.hutool.json.JSONUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.live.entity.dos.LiveRoom;
import cn.lili.modules.live.entity.dto.LiveRoomSearchDTO;
import cn.lili.modules.live.entity.enums.LiveStautsEnum;
import cn.lili.modules.live.entity.vos.LiveRoomDetailVO;
import cn.lili.modules.live.entity.vos.LiveRoomVO;
import cn.lili.modules.live.mapper.LiveRoomMapper;
import cn.lili.modules.live.service.LiveRoomService;
import cn.lili.modules.live.service.LiveUserService;
import cn.lili.modules.live.util.GenerateUserSig;
import cn.lili.modules.live.util.MqttUtil;
import cn.lili.modules.live.util.TencentLiveUtil;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.ImSetting;
import cn.lili.modules.system.entity.dto.LiveSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.Date;
import java.util.List;

/**
 * @author chc
 * @since 2022/6/2114:46
 */
@Service
@RequiredArgsConstructor
public class LiveRoomServiceImpl implements LiveRoomService {

    /** 直播间详情缓存时长（秒） */
    private static final Long LIVE_DETAIL_CACHE_TIME = 86400L;
    /** 直播间 MQTT 主题前缀 */
    private static final String LIVE_ROOM = "room/";

    /** 直播间数据访问 */
    private final LiveRoomMapper liveRoomMapper;
    /** 缓存服务 */
    private final Cache cache;
    /** 腾讯云直播工具 */
    private final TencentLiveUtil tencentLiveUtil;
    /** 直播用户服务 */
    private final LiveUserService liveUserService;
    /** 订单服务 */
    private final OrderService orderService;
    /** MQTT 消息推送工具 */
    private final MqttUtil mqttUtil;
    /** 系统设置服务 */
    private final SettingService settingService;

    @Override
    public LiveRoom getById(String id) {
        return liveRoomMapper.selectById(id);
    }

    @Override
    public boolean removeById(String id) {
        return liveRoomMapper.deleteById(id) > 0;
    }

    @Override
    public IPage<LiveRoom> queryPage(LiveRoomSearchDTO liveRoomSearchDTO) {
        return liveRoomMapper.selectPage(PageUtil.initPage(liveRoomSearchDTO), liveRoomSearchDTO.getQueryWrapper());
    }

    @Override
    public List<LiveRoom> queryList(LiveRoomSearchDTO liveRoomSearchDTO) {
        return liveRoomMapper.selectList(liveRoomSearchDTO.getQueryWrapper());
    }

    @Override
    public boolean createLiveRoom(LiveRoom liveRoom) {
        liveRoom.setStoreId("-1");
        liveRoom.setStoreName("平台");
        liveRoom.setEndTime(null);

        liveRoom.setLiveStatus(LiveStautsEnum.NEW.name());
        //生成直播编码
        liveRoom.setSn(SnowFlake.createStr("L"));
        //获取推流地址
        tencentLiveUtil.getPushUrl(liveRoom);
        tencentLiveUtil.getPullUrl(liveRoom);
        return liveRoomMapper.insert(liveRoom) > 0;
    }

    @Override
    public boolean editLiveRoom(LiveRoom liveRoom) {
        boolean update = liveRoomMapper.updateById(liveRoom) > 0;
        removeLiveRoomCache(liveRoom);
        return update;
    }

    @Override
    public void startLiveRoom(String LiveRoomId) {
        LiveRoom liveRoom = liveRoomMapper.selectById(LiveRoomId);
        // 1. 校验直播流是否存在
        if (liveRoom == null) {
            throw new ServiceException(ResultCode.LIVE_ROOM_NOT_EXIST);
        }

        // 2. 校验直播流是否为新直播
        if (liveRoom.getLiveStatus().equals(LiveStautsEnum.LIVING.name())) {
            throw new ServiceException(ResultCode.LIVE_ROOM_NOT_LIVING);
        }
        //创建IM群组
        if (ObjectUtil.isNull(liveRoom.getImGroupId())) {
            tencentLiveUtil.createImGroup(liveRoom);
        }
        // 6. 更新直播流状态为直播中
        liveRoom.setLiveStatus(LiveStautsEnum.LIVING.name());
        liveRoomMapper.updateById(liveRoom);
        sendLiveData(liveRoom);
    }

    @Override
    public void endLiveRoom(String LiveRoomId) {
        LiveRoom liveRoom = liveRoomMapper.selectById(LiveRoomId);
        // 1. 校验直播流是否存在
        if (liveRoom == null) {
            throw new ServiceException(ResultCode.LIVE_ROOM_NOT_EXIST);
        }

        // 2. 校验直播流是否为直播中
        if (!liveRoom.getLiveStatus().equals(LiveStautsEnum.LIVING.name())) {
            throw new ServiceException(ResultCode.LIVE_ROOM_NOT_ENDED);
        }
        // 6. 更新直播流状态为已结束
        liveRoom.setLiveStatus(LiveStautsEnum.ENDED.name());
        liveRoom.setEndTime(new Date());

        //获取真实观看人数
        liveRoom.setActualViewNumber(liveUserService.queryLiveUserCount(LiveRoomId));
        //获取评论人数
        Object commentUserList = cache.get(CachePrefix.LIVE_ACTIVITY_COMMENT_USER + LiveRoomId);
        if (ObjectUtil.isNotNull(commentUserList)) {
            liveRoom.setCommentPeopleNumber(((List<Integer>) commentUserList).size());
        } else {
            liveRoom.setCommentPeopleNumber(0);
        }
        Object commentCount = cache.get(CachePrefix.LIVE_ACTIVITY_COMMENT + LiveRoomId);
        //获取评论数
        if (ObjectUtil.isNotNull(commentCount)) {
            liveRoom.setTotalComments((Integer) commentCount);
        } else {
            liveRoom.setTotalComments(0);
        }
        //直播结束切断推流
        tencentLiveUtil.forbidLiveStream(liveRoom.getId());
        liveRoomMapper.updateById(liveRoom);
        sendLiveData(liveRoom);
    }

    @Override
    public LiveRoom getLiveRoomUserDetail(String id) {
        LiveRoom liveRoom = queryDetailByCache(id);
        //从缓存获取查看人数
        //根据人数随机生成观看数
        Long counter = getViewCount(id);
        liveRoom.setViewerCount((counter.intValue() * 3));
        //存入缓存
        setLiveCache(liveRoom);
        return liveRoom;
    }

    @Override
    public boolean editLiveMessageAuth(String id, Boolean authFlag) {
        LiveRoom liveRoom = liveRoomMapper.selectById(id);
        liveRoom.setAuthFlag(authFlag);
        setLiveCache(liveRoom);
        return liveRoomMapper.updateById(liveRoom) > 0;
    }

    @Override
    public LiveRoomVO getLiveRoomDetailVO(String id) {
        LiveRoom liveRoom = liveRoomMapper.selectById(id);
        LiveRoomVO liveRoomVO = new LiveRoomVO();
        BeanUtil.copyProperties(liveRoom, liveRoomVO);
        //从缓存获取评论人数
        String commentUserKey = CachePrefix.LIVE_ACTIVITY_COMMENT_USER + id;
        Integer commentUserCount = cache.counter(commentUserKey).intValue();
        liveRoomVO.setCommentPeopleNumber(commentUserCount);

        //从缓存获取评论数量
        String commentKey = CachePrefix.LIVE_ACTIVITY_COMMENT + id;
        Integer commentCount = 0;
        Object commentCountObj = cache.get(commentKey);
        if (ObjectUtil.isNotNull(commentCountObj)) {
            commentCount = (Integer) commentCountObj;
        }
        liveRoomVO.setTotalComments(commentCount);

        //从缓存获取查看人数

        Double rate = 0D;
        Long counter = getViewCount(id);
        if (counter > 0) {
            rate = ((double) commentUserCount / counter.intValue()) * 100;
        }
        liveRoomVO.setActualViewNumber(Long.valueOf(counter.intValue()));

        liveRoomVO.setInteractionRate(rate);

        orderService.countLiveOrderData(liveRoomVO);


        Setting setting = settingService.get(SettingEnum.LIVE_SETTING.name());
        if (setting != null && ObjectUtil.isNotEmpty(setting.getSettingValue())) {
            LiveSetting liveSetting = JSONUtil.toBean(setting.getSettingValue(), LiveSetting.class);
            liveRoomVO.setImSdkAppid(liveSetting.getImSdkAppid());
            liveRoomVO.setSecretId(liveSetting.getSecretId());
            liveRoomVO.setAdminUserSig(generateAdminUserSig(liveSetting));
        }
        return liveRoomVO;
    }

    @Override
    public Long getViewCount(String liveRoomId) {
        //从缓存获取查看人数
        String viewKey = CachePrefix.LIVE_ACTIVITY_VIEW + liveRoomId;
        return cache.counter(viewKey);
    }

    @Override
    public LiveRoomDetailVO queryDetail(String liveRoomId) {
        LiveRoom liveRoom = this.queryDetailByCache(liveRoomId);
        if (liveRoom == null) {
            return null;
        }
        LiveRoomDetailVO detailVO = new LiveRoomDetailVO();
        BeanUtil.copyProperties(liveRoom, detailVO);

        Setting setting = settingService.get(SettingEnum.LIVE_SETTING.name());
        LiveSetting liveSetting = JSONUtil.toBean(setting.getSettingValue(), LiveSetting.class);
        detailVO.setImSdkAppid(liveSetting.getImSdkAppid());
        detailVO.setSecretId(liveSetting.getSecretId());
        return detailVO;
    }

    /**
     * 清除直播间详情缓存。
     *
     * @param liveRoom 直播间实体
     */
    private void removeLiveRoomCache(LiveRoom liveRoom) {
        cache.remove(CachePrefix.LIVE_DETAIL.getPrefix() + liveRoom.getId());
    }

    /**
     * 优先从缓存查询直播间详情，未命中时回源数据库并写入缓存。
     *
     * @param id 直播间主键 ID
     * @return 直播间实体
     */
    private LiveRoom queryDetailByCache(String id) {
        Object liveRoomObj = cache.get(CachePrefix.LIVE_DETAIL + id);
        if (ObjectUtil.isNotNull(liveRoomObj)) {
            return (LiveRoom) liveRoomObj;
        } else {
            LiveRoom liveRoom = liveRoomMapper.selectById(id);
            setLiveCache(liveRoom);
            return liveRoom;
        }
    }

    /**
     * 将直播间详情写入缓存。
     *
     * @param liveRoom 直播间实体
     */
    private void setLiveCache(LiveRoom liveRoom) {
        cache.put(CachePrefix.LIVE_DETAIL + liveRoom.getId(), liveRoom, LIVE_DETAIL_CACHE_TIME);
    }

    /**
     * 清除直播间详情缓存并通过 MQTT 推送最新直播间状态。
     *
     * @param liveRoom 直播间实体
     */
    private void sendLiveData(LiveRoom liveRoom) {
        //清除缓存
        cache.remove(CachePrefix.LIVE_DETAIL + liveRoom.getId());
        //发送mqtt消息
        String jsonStr = JSONUtil.toJsonStr(liveRoom);
        mqttUtil.sendSensorData(LIVE_ROOM + liveRoom.getId(), jsonStr);
    }

    /**
     * 为管理端直播中控台在服务端签发腾讯云 IM UserSig，避免向浏览器下发 IM SecretKey。
     *
     * @param liveSetting 直播系统配置
     * @return 管理端 IM 用户签名；未配置 IM SDKAppID 或 SecretKey 时返回空字符串
     */
    private String generateAdminUserSig(LiveSetting liveSetting) {
        if (liveSetting == null) {
            return "";
        }
        return GenerateUserSig.genTestUserSig("admin", liveSetting.getImSdkAppid(), liveSetting.getImSdkSecretKey());
    }

}
