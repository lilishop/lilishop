package cn.lili.modules.connect.serviceimpl;

import cn.hutool.core.util.StrUtil;
import cn.hutool.http.HtmlUtil;
import cn.lili.common.enums.ClientTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.token.Token;
import cn.lili.common.utils.HttpUtils;
import cn.lili.common.utils.UuidUtils;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.message.MessageSendCallbackBuilder;
import cn.lili.modules.connect.entity.Connect;
import cn.lili.modules.connect.entity.dto.AuthToken;
import cn.lili.modules.connect.entity.dto.ConnectAuthUser;
import cn.lili.modules.connect.entity.dto.MemberConnectLoginMessage;
import cn.lili.modules.connect.entity.dto.WechatMPLoginParams;
import cn.lili.modules.connect.entity.enums.ConnectEnum;
import cn.lili.modules.connect.entity.enums.SourceEnum;
import cn.lili.modules.connect.mapper.ConnectMapper;
import cn.lili.modules.connect.service.ConnectService;
import cn.lili.modules.connect.support.ConnectBindingSupport;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dto.ConnectQueryDTO;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.member.token.MemberTokenGenerate;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.connect.WechatConnectSetting;
import cn.lili.modules.system.entity.dto.connect.dto.WechatConnectSettingItem;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.rocketmq.tags.MemberTagsEnum;
import com.alibaba.fastjson2.JSON;
import com.alibaba.fastjson2.JSONObject;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.bouncycastle.jce.provider.BouncyCastleProvider;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import javax.crypto.Cipher;
import javax.crypto.spec.IvParameterSpec;
import javax.crypto.spec.SecretKeySpec;
import java.nio.charset.StandardCharsets;
import java.security.AlgorithmParameters;
import java.security.Security;
import java.util.*;

/**
 * 联合登录接口实现
 * 绑定基础读写由独立组件提供，会员支持类不反向依赖本服务。
 *
 * @author Chopper
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class ConnectServiceImpl implements ConnectService {

    /** 联合登录存储层 */
    private final ConnectMapper connectMapper;
    /** 系统设置服务 */
    private final SettingService settingService;
    /** 客户服务 */
    private final MemberService memberService;
    /** 联合登录绑定支持组件 */
    private final ConnectBindingSupport connectBindings;
    /** 客户令牌生成器 */
    private final MemberTokenGenerate memberTokenGenerate;
    /** 消息队列发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;
    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    @Override
    public Connect getOne(Wrapper<Connect> queryWrapper) {
        return connectMapper.selectOne(queryWrapper);
    }

    @Override
    public Connect getOne(Wrapper<Connect> queryWrapper, boolean throwEx) {
        return connectMapper.selectOne(queryWrapper, throwEx);
    }

    @Override
    public List<Connect> list(Wrapper<Connect> queryWrapper) {
        return connectMapper.selectList(queryWrapper);
    }

    @Override
    public boolean save(Connect connect) {
        return connectMapper.insert(connect) > 0;
    }

    @Override
    public boolean updateById(Connect connect) {
        return connectMapper.updateById(connect) > 0;
    }

    @Override
    public boolean remove(Wrapper<Connect> queryWrapper) {
        return connectMapper.delete(queryWrapper) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Token unionLoginCallback(ConnectAuthUser authUser, String uuid) {
        return this.unionLoginCallback(authUser, false);
    }

    @Override
    public void bind(String unionId, String type) {
        AuthUser authUser = Objects.requireNonNull(UserContext.getCurrentUser());
        Connect connect = new Connect(authUser.getId(), unionId, type);
        connectMapper.insert(connect);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void unbind(String type) {
        LambdaQueryWrapper<Connect> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(Connect::getUserId, UserContext.getCurrentUser().getId());
        queryWrapper.eq(Connect::getUnionType, type);
        connectMapper.delete(queryWrapper);
    }

    @Override
    public List<String> bindList() {
        LambdaQueryWrapper<Connect> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(Connect::getUserId, UserContext.getCurrentUser().getId());
        List<Connect> connects = connectMapper.selectList(queryWrapper);
        List<String> keys = new ArrayList<>();
        connects.forEach(item -> keys.add(item.getUnionType()));
        return keys;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Token miniProgramAutoLogin(WechatMPLoginParams params) {
        Map<String, String> map = new HashMap<>(3);
        //得到微信小程序联合登录信息
        JSONObject json = this.getConnect(params.getCode());
        //存储session key 后续登录用得到
        String sessionKey = json.getString("session_key");
        String unionId = json.getString("unionid");
        String openId = json.getString("openid");
        map.put("sessionKey", sessionKey);
        map.put("unionId", unionId);
        map.put("openId", openId);

        //微信联合登录参数
        return phoneMpBindAndLogin(map.get("sessionKey"), params, map.get("openId"), map.get("unionId"));
    }

    @Override
    public Connect queryConnect(ConnectQueryDTO connectQueryDTO) {
        return connectBindings.queryConnect(connectQueryDTO);
    }

    @Override
    public void deleteByMemberId(String userId) {
        connectBindings.deleteByMemberId(userId);
    }

    /**
     * 成功登录，则检测cookie中的信息，进行客户绑定
     *
     * @param userId  用户ID
     * @param unionId 第三方用户ID
     * @param type    类型
     */
    @Override
    public void loginBindUser(String userId, String unionId, String type) {
        Connect existedByUnionId = this.queryConnect(
                ConnectQueryDTO.builder().unionId(unionId).build()
        );
        if (existedByUnionId != null) {
            if (!existedByUnionId.getUserId().equals(userId)) {
                connectMapper.deleteById(existedByUnionId.getId());
                connectMapper.insert(new Connect(userId, unionId, type));
            } else {
                if (!Objects.equals(existedByUnionId.getUnionType(), type)) {
                    existedByUnionId.setUnionType(type);
                    connectMapper.updateById(existedByUnionId);
                }
            }
            return;
        }
        Connect connect = this.queryConnect(
                ConnectQueryDTO.builder().unionId(unionId).unionType(type).build()
        );
        //如果未绑定则直接绑定
        if (connect == null) {
            connect = new Connect(userId, unionId, type);
            connectMapper.insert(connect);
            //如果已绑定不是当前用户信息则删除绑定信息，重新绑定
        } else if (!connect.getUserId().equals(userId)) {
            connectMapper.deleteById(connect.getId());
            this.loginBindUser(userId, unionId, type);
        }
    }

    /**
     * 判断指定用户是否已绑定对应类型的联合登录账号
     *
     * @param userId    用户ID
     * @param unionType 联合登录类型
     * @return 是否已绑定
     */
    @Override
    public boolean isBound(String userId, String unionType) {
        if (StrUtil.isBlank(userId) || StrUtil.isBlank(unionType)) {
            return false;
        }
        Long count = connectMapper.selectCount(new LambdaQueryWrapper<Connect>()
                .eq(Connect::getUserId, userId)
                .eq(Connect::getUnionType, unionType));
        return count != null && count > 0;
    }

    /**
     * 通过微信返回等code 获取openid 等信息
     *
     * @param code 微信code
     * @return 微信返回的信息
     */
    public JSONObject getConnect(String code) {
        WechatConnectSettingItem setting = getWechatMPSetting();
        String url = "https://api.weixin.qq.com/sns/jscode2session?" +
                "appid=" + setting.getAppId() + "&" +
                "secret=" + setting.getAppSecret() + "&" +
                "js_code=" + code + "&" +
                "grant_type=authorization_code";
        String content = HttpUtils.doGet(url, "UTF-8", 100, 1000);
        return JSON.parseObject(content);
    }

    /**
     * 手机号 绑定 且 自动登录
     *
     * @param sessionKey 微信sessionKey
     * @param params     微信小程序自动登录参数
     * @param openId     微信openid
     * @param unionId    微信unionid
     * @return token
     * @throws RuntimeException 授权或登录失败时向外抛出，避免返回空 token 并确保事务回滚
     */
    @Transactional(rollbackFor = Exception.class)
    public Token phoneMpBindAndLogin(String sessionKey, WechatMPLoginParams params, String openId, String unionId) {
        try {
            String encryptedData = params.getEncryptedData();
            String iv = params.getIv();
            JSONObject userInfo = this.getUserInfo(encryptedData, sessionKey, iv);

            ConnectAuthUser connectAuthUser = new ConnectAuthUser();
            connectAuthUser.setUuid(openId);
            connectAuthUser.setNickname(params.getNickName());
            connectAuthUser.setAvatar(params.getImage());

            if (userInfo.containsKey("purePhoneNumber")) {
                String phone = (String) userInfo.get("purePhoneNumber");
                connectAuthUser.setUsername("m" + phone);
                connectAuthUser.setPhone(phone);
            } else {
                connectAuthUser.setUsername(UuidUtils.getUUID());
            }
            connectAuthUser.setSource(ConnectEnum.WECHAT);
            connectAuthUser.setType(ClientTypeEnum.WECHAT_MP);

            AuthToken authToken = new AuthToken();
            authToken.setUnionId(unionId);
            connectAuthUser.setToken(authToken);
            return this.unionLoginCallback(connectAuthUser, true);
        } catch (Exception e) {
            log.error("手机号绑定自动登录异常", e);
            throw e;
        }
    }

    /**
     * 解密，获取微信信息。仅在密文解码边界恢复 XSS 清洗产生的 HTML 实体，
     * 恢复后立即执行严格 Base64 解码，不将反转义后的内容用于 HTML 展示。
     *
     * @param encryptedData 加密信息
     * @param sessionKey    微信sessionKey
     * @param iv            微信解密向量
     * @return 用户信息
     * @throws ServiceException 参数编码非法或解密失败
     */
    public JSONObject getUserInfo(String encryptedData, String sessionKey, String iv) {
        try {
            // 客户端参数经过 XSS 清洗；服务端取得的 sessionKey 保持原样，禁止记录密钥和手机号明文。
            byte[] dataByte = Base64.getDecoder().decode(HtmlUtil.unescape(encryptedData));
            byte[] keyByte = Base64.getDecoder().decode(sessionKey);
            byte[] ivByte = Base64.getDecoder().decode(HtmlUtil.unescape(iv));
            //如果密钥不足16位，那么就补足
            int base = 16;
            if (keyByte.length % base != 0) {
                int groups = keyByte.length / base + (keyByte.length % base != 0 ? 1 : 0);
                byte[] temp = new byte[groups * base];
                Arrays.fill(temp, (byte) 0);
                System.arraycopy(keyByte, 0, temp, 0, keyByte.length);
                keyByte = temp;
            }
            Security.addProvider(new BouncyCastleProvider());
            Cipher cipher = Cipher.getInstance("AES/CBC/PKCS7Padding");
            SecretKeySpec spec = new SecretKeySpec(keyByte, "AES");
            AlgorithmParameters parameters = AlgorithmParameters.getInstance("AES");
            parameters.init(new IvParameterSpec(ivByte));
            cipher.init(Cipher.DECRYPT_MODE, spec, parameters);
            byte[] resultByte = cipher.doFinal(dataByte);
            if (null != resultByte && resultByte.length > 0) {
                String result = new String(resultByte, StandardCharsets.UTF_8);
                return JSON.parseObject(result);
            }
        } catch (Exception e) {
            log.error("解密，获取微信信息错误", e);
        }
        throw new ServiceException(ResultCode.USER_CONNECT_ERROR);
    }

    /**
     * 第三方联合登录
     * 1.判断是否使用开放平台：使用开放平台则使用 UnionId 登录，否则使用 OpenId 登录
     * 2.用户登录后发送第三方登录异步消息并签发令牌
     *
     * @param authUser 第三方登录封装类
     * @param longTerm 是否长时间有效
     * @return token
     */
    private Token unionLoginCallback(ConnectAuthUser authUser, boolean longTerm) {
        try {
            Member member = null;
            //判断是否传递手机号，如果传递手机号则使用手机号登录
            if (StrUtil.isNotBlank(authUser.getPhone())) {
                member = memberService.findByMobile(authUser.getPhone());
            }
            //如果未查到手机号的客户则使用第三方登录
            if (member == null) {
                LambdaQueryWrapper<Connect> queryWrapper = new LambdaQueryWrapper<>();
                //使用UnionId登录
                if (authUser.getToken() != null && StrUtil.isNotBlank(authUser.getToken().getUnionId())) {
                    queryWrapper.eq(Connect::getUnionId, authUser.getToken().getUnionId())
                            .eq(Connect::getUnionType, authUser.getSource());
                } else {
                    //使用OpenID登录
                    SourceEnum sourceEnum = SourceEnum.getSourceEnum(authUser.getSource(), authUser.getType());
                    queryWrapper.eq(Connect::getUnionId, authUser.getUuid())
                            .eq(Connect::getUnionType, sourceEnum.name());
                }

                //查询绑定关系
                Connect connect = connectMapper.selectOne(queryWrapper, false);
                if (connect == null) {
                    member = memberService.autoRegister(authUser);
                } else {
                    //查询客户
                    member = memberService.getById(connect.getUserId());
                    //如果未绑定客户，则把刚才查询到的联合登录表数据删除
                    if (member == null) {
                        connectMapper.delete(queryWrapper);
                        member = memberService.autoRegister(authUser);
                    }
                }
            }

            //发送用户第三方登录消息
            MemberConnectLoginMessage memberConnectLoginMessage = new MemberConnectLoginMessage();
            memberConnectLoginMessage.setMember(member);
            memberConnectLoginMessage.setConnectAuthUser(authUser);
            String destination =
                    messageTopicProperties.getMemberTopic() + ":" + MemberTagsEnum.MEMBER_CONNECT_LOGIN.name();
            liliMessageTemplate.asyncSend(destination, JSON.toJSONString(memberConnectLoginMessage),
                    MessageSendCallbackBuilder.commonCallback());

            return memberTokenGenerate.createToken(member, longTerm);
        } catch (Exception e) {
            log.error("联合登录失败：", e);
            throw e;
        }
    }

    /**
     * 获取微信小程序配置
     *
     * @return 微信小程序配置
     */
    private WechatConnectSettingItem getWechatMPSetting() {
        Setting setting = settingService.get(SettingEnum.WECHAT_CONNECT.name());
        WechatConnectSetting wechatConnectSetting = JSON.parseObject(setting.getSettingValue(),
                WechatConnectSetting.class);
        if (wechatConnectSetting == null) {
            throw new ServiceException(ResultCode.WECHAT_CONNECT_NOT_EXIST);
        }
        for (WechatConnectSettingItem wechatConnectSettingItem : wechatConnectSetting.getWechatConnectSettingItems()) {
            if (wechatConnectSettingItem.getClientType().equals(ClientTypeEnum.WECHAT_MP.name())) {
                return wechatConnectSettingItem;
            }
        }
        throw new ServiceException(ResultCode.WECHAT_CONNECT_NOT_EXIST);
    }
}
