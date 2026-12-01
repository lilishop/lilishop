package cn.lili.modules.live.util;

import cn.hutool.core.util.URLUtil;
import cn.hutool.http.HttpRequest;
import cn.hutool.http.HttpResponse;
import cn.hutool.json.JSONUtil;
import cn.lili.modules.live.entity.dos.LiveMessage;
import cn.lili.modules.live.entity.dos.LiveRoom;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.LiveSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import com.tencentcloudapi.common.AbstractModel;
import com.tencentcloudapi.common.Credential;
import com.tencentcloudapi.common.exception.TencentCloudSDKException;
import com.tencentcloudapi.common.profile.ClientProfile;
import com.tencentcloudapi.common.profile.HttpProfile;
import com.tencentcloudapi.live.v20180801.LiveClient;
import com.tencentcloudapi.live.v20180801.models.ForbidLiveStreamRequest;
import com.tencentcloudapi.live.v20180801.models.ForbidLiveStreamResponse;
import com.tencentcloudapi.live.v20180801.models.ResumeLiveStreamRequest;
import com.tencentcloudapi.live.v20180801.models.ResumeLiveStreamResponse;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ThreadLocalRandom;

/**
 * 腾讯云直播工具类
 *
 * @author chc
 * @since 2022/6/2114:46
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class TencentLiveUtil {

    private static final char[] DIGITS_LOWER =
            {'0', '1', '2', '3', '4', '5', '6', '7', '8', '9', 'a', 'b', 'c', 'd', 'e', 'f'};

    private static final String TIM_API_HOST = "https://console.tim.qq.com";

    /** 系统设置服务 */
    private final SettingService settingService;

    /**
     * 自定义推流地址
     *
     * @param liveRoom 直播活动
     */
    public void getPushUrl(LiveRoom liveRoom) {
        long futureTimestamp = liveRoom.getStartTime().toInstant()
                .plus(30, ChronoUnit.DAYS)
                .getEpochSecond();
        LiveSetting liveSetting = getLiveSetting();
        liveRoom.setPushStreamServer("rtmp://" + liveSetting.getDomain() + "/" + liveSetting.getAppName() + "/");
        liveRoom.setPushStreamCode(liveSetting.getStreamName() + liveRoom.getSn() + getSafeUrl(liveSetting.getKey(), liveSetting.getStreamName() + liveRoom.getSn(), futureTimestamp));
    }

    /**
     * 拼接带码率模板的拉流地址
     *
     * @param liveRoom 直播活动
     * @param template 转码模板名称
     * @return 拉流地址
     */
    public String getPullUrlWithCodeRate(LiveRoom liveRoom, String template) {
        LiveSetting liveSetting = getLiveSetting();
        return "https://" + liveSetting.getPullDomain() + "/" + liveSetting.getAppName() + "/" + liveSetting.getStreamName() + liveRoom.getSn() + "_" + template + ".flv";
    }

    /**
     * 生成默认拉流地址并回填到直播间对象
     *
     * @param liveRoom 直播活动
     */
    public void getPullUrl(LiveRoom liveRoom) {
        LiveSetting liveSetting = getLiveSetting();
        liveRoom.setPullStreamUrl("https://" + liveSetting.getPullDomain() + "/" + liveSetting.getAppName() + "/" + liveSetting.getStreamName() + liveRoom.getSn() + ".flv");
    }

    /**
     * 创建腾讯云 IM 直播互动群组并回填群组 ID
     *
     * @param liveRoom 直播活动
     */
    public void createImGroup(LiveRoom liveRoom) {
        LiveSetting liveSetting = getLiveSetting();
        String userSig = GenerateUserSig.genTestUserSig("administrator", liveSetting.getImSdkAppid(), liveSetting.getImSdkSecretKey());
        long unsignedInt = Integer.toUnsignedLong(ThreadLocalRandom.current().nextInt());

        Map<String, Object> contentTypeMap = new HashMap<>();
        contentTypeMap.put("Owner_Account", "administrator");
        contentTypeMap.put("Type", "AVChatRoom");
        long timestampMillis = System.currentTimeMillis();
        String groupId = "20" + timestampMillis;
        contentTypeMap.put("GroupId", groupId);
        contentTypeMap.put("Name", "ZSYK" + liveRoom.getId());
        String contentTypeJson = JSONUtil.toJsonStr(contentTypeMap);

        try {
            HttpResponse response = postTimRequest("/v4/group_open_http_svc/create_group",
                    liveSetting, userSig, unsignedInt, contentTypeJson);
            log.info("创建 IM 群组响应: status={}, body={}", response.getStatus(), response.body());
            if (response.isOk()) {
                liveRoom.setImGroupId(groupId);
            }
        } catch (Exception e) {
            log.error("创建 IM 群组失败", e);
        }
    }

    /**
     * 向直播间 IM 群组发送文本消息
     *
     * @param liveMessage 直播消息对象
     */
    public void sendMessage(LiveMessage liveMessage) {
        LiveSetting liveSetting = getLiveSetting();
        String userSig = GenerateUserSig.genTestUserSig("administrator", liveSetting.getImSdkAppid(), liveSetting.getImSdkSecretKey());
        long unsignedInt = Integer.toUnsignedLong(ThreadLocalRandom.current().nextInt());

        Map<String, Object> contentTypeMap = new HashMap<>();
        contentTypeMap.put("Random", ThreadLocalRandom.current().nextInt(1000000, 10000000));
        contentTypeMap.put("GroupId", liveMessage.getImGroupId());
        contentTypeMap.put("From_Account", liveMessage.getUserId());

        List<Map<String, Object>> msgBodyList = new ArrayList<>();
        Map<String, Object> msgBodyMap = new HashMap<>();
        msgBodyMap.put("MsgType", "TIMTextElem");
        Map<String, String> msgContentMap = new HashMap<>();
        msgContentMap.put("Text", liveMessage.getMessage());
        msgBodyMap.put("MsgContent", msgContentMap);
        msgBodyList.add(msgBodyMap);
        contentTypeMap.put("MsgBody", msgBodyList);
        String contentTypeJson = JSONUtil.toJsonStr(contentTypeMap);

        try {
            HttpResponse response = postTimRequest("/v4/group_open_http_svc/send_group_msg",
                    liveSetting, userSig, unsignedInt, contentTypeJson);
            log.info("发送消息: {}, 发送人: {}, 响应: status={}, body={}",
                    liveMessage.getMessage(), liveMessage.getUserName(), response.getStatus(), response.body());
        } catch (Exception e) {
            log.error("发送 IM 消息失败", e);
        }
    }

    /**
     * 撤回指定用户在直播间 IM 群组内的全部消息
     *
     * @param userId  用户 ID
     * @param groupId IM 群组 ID
     */
    public void removeUserAllMessage(String userId, String groupId) {
        LiveSetting liveSetting = getLiveSetting();
        String userSig = GenerateUserSig.genTestUserSig("administrator", liveSetting.getImSdkAppid(), liveSetting.getImSdkSecretKey());
        long unsignedInt = Integer.toUnsignedLong(ThreadLocalRandom.current().nextInt());

        Map<String, Object> contentTypeMap = new HashMap<>();
        contentTypeMap.put("GroupId", groupId);
        contentTypeMap.put("Sender_Account", userId);
        String contentTypeJson = JSONUtil.toJsonStr(contentTypeMap);

        try {
            HttpResponse response = postTimRequest("/v4/group_open_http_svc/delete_group_msg_by_sender",
                    liveSetting, userSig, unsignedInt, contentTypeJson);
            log.info("撤回消息: userId={}, groupId={}, status={}, body={}",
                    userId, groupId, response.getStatus(), response.body());
        } catch (Exception e) {
            log.error("撤回 IM 消息失败", e);
        }
    }

    /**
     * 禁止指定直播流推流
     *
     * @param liveStreamId 直播流编号（通常为直播间编号）
     */
    public void forbidLiveStream(String liveStreamId) {
        LiveSetting liveSetting = getLiveSetting();
        try {
            Credential cred = createCredential();
            HttpProfile httpProfile = new HttpProfile();
            httpProfile.setEndpoint("live.tencentcloudapi.com");
            ClientProfile clientProfile = new ClientProfile();
            clientProfile.setHttpProfile(httpProfile);
            LiveClient client = new LiveClient(cred, "", clientProfile);
            ForbidLiveStreamRequest req = new ForbidLiveStreamRequest();
            req.setAppName(liveSetting.getAppName());
            req.setDomainName(liveSetting.getDomain());
            req.setStreamName(liveSetting.getStreamName() + liveStreamId);
            ForbidLiveStreamResponse resp = client.ForbidLiveStream(req);
            log.info("禁推流结果: {}", AbstractModel.toJsonString(resp));
        } catch (TencentCloudSDKException e) {
            log.error("断开连接错误:{}", e.getMessage(), e);
        }
    }

    /**
     * 恢复指定直播流推流
     *
     * @param liveStreamId 直播流编号（通常为直播间编号）
     */
    public void resumeLiveStream(String liveStreamId) {
        LiveSetting liveSetting = getLiveSetting();
        try {
            Credential cred = createCredential();
            HttpProfile httpProfile = new HttpProfile();
            httpProfile.setEndpoint("live.tencentcloudapi.com");
            ClientProfile clientProfile = new ClientProfile();
            clientProfile.setHttpProfile(httpProfile);
            LiveClient client = new LiveClient(cred, "", clientProfile);
            ResumeLiveStreamRequest req = new ResumeLiveStreamRequest();
            req.setAppName(liveSetting.getAppName());
            req.setDomainName(liveSetting.getDomain());
            req.setStreamName(liveSetting.getStreamName() + liveStreamId);
            ResumeLiveStreamResponse resp = client.ResumeLiveStream(req);
            log.info("恢复推流结果: {}", AbstractModel.toJsonString(resp));
        } catch (TencentCloudSDKException e) {
            log.error("恢复连接错误:{}", e.getMessage(), e);
        }
    }

    /**
     * 发送腾讯云 IM REST API POST 请求
     *
     * @param path        接口路径
     * @param liveSetting 直播系统配置
     * @param userSig     管理员签名
     * @param random      随机无符号整数
     * @param bodyJson    JSON 请求体
     * @return HTTP 响应对象
     */
    private HttpResponse postTimRequest(String path, LiveSetting liveSetting, String userSig,
                                          long random, String bodyJson) {
        String url = TIM_API_HOST + path
                + "?sdkappid=" + URLUtil.encodeAll(liveSetting.getImSdkAppid())
                + "&identifier=administrator"
                + "&usersig=" + URLUtil.encodeAll(userSig)
                + "&random=" + random
                + "&contenttype=json";
        return HttpRequest.post(url)
                .body(bodyJson)
                .contentType("application/json;charset=UTF-8")
                .timeout(10000)
                .execute();
    }

    /**
     * 生成腾讯云推流防盗链鉴权查询参数
     *
     * @param key        推流鉴权密钥
     * @param streamName 完整流名称
     * @param txTime     过期时间戳（秒）
     * @return 带 txSecret 与 txTime 的查询参数串；计算异常时返回空串
     */
    private String getSafeUrl(String key, String streamName, long txTime) {
        String input = key + streamName + Long.toHexString(txTime).toUpperCase();
        try {
            MessageDigest messageDigest = MessageDigest.getInstance("MD5");
            String txSecret = byteArrayToHexString(messageDigest.digest(input.getBytes(StandardCharsets.UTF_8)));
            return "?txSecret=" + txSecret + "&txTime=" + Long.toHexString(txTime).toUpperCase();
        } catch (NoSuchAlgorithmException e) {
            log.error("生成推流鉴权失败", e);
            return "";
        }
    }

    /**
     * 根据直播配置构造腾讯云 API 访问凭证
     *
     * @return 腾讯云认证凭证
     */
    private Credential createCredential() {
        LiveSetting liveSetting = getLiveSetting();
        return new Credential(liveSetting.getSecretId(), liveSetting.getSecretKey());
    }

    /**
     * 读取并反序列化系统直播配置
     *
     * @return 直播配置对象
     */
    private LiveSetting getLiveSetting() {
        Setting setting = settingService.get(SettingEnum.LIVE_SETTING.name());
        return JSONUtil.toBean(setting.getSettingValue(), LiveSetting.class);
    }

    /**
     * 将字节数组转换为小写十六进制字符串
     *
     * @param data 原始字节数组
     * @return 十六进制字符串
     */
    private static String byteArrayToHexString(byte[] data) {
        char[] out = new char[data.length << 1];
        for (int i = 0, j = 0; i < data.length; i++) {
            out[j++] = DIGITS_LOWER[(0xF0 & data[i]) >>> 4];
            out[j++] = DIGITS_LOWER[0x0F & data[i]];
        }
        return new String(out);
    }
}
