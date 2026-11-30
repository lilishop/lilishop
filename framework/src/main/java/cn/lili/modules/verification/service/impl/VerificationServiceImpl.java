package cn.lili.modules.verification.service.impl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.StringUtils;
import cn.lili.common.vo.SerializableStream;
import cn.hutool.json.JSONUtil;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.VerificationSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.verification.SliderImageUtil;
import cn.lili.modules.verification.entity.dos.VerificationSource;
import cn.lili.modules.verification.entity.dto.VerificationDTO;
import cn.lili.modules.verification.entity.enums.VerificationEnums;
import cn.lili.modules.verification.entity.enums.VerificationSourceEnum;
import cn.lili.modules.verification.service.VerificationService;
import cn.lili.modules.verification.service.VerificationSourceService;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.stereotype.Component;

import java.io.InputStream;
import java.net.URI;
import java.net.URL;
import java.util.List;
import java.util.Map;
import java.util.Random;

/**
 * 认证处理类
 *
 * @author Chopper
 * @version v1.0
 * 2020-11-17 14:59
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class VerificationServiceImpl implements VerificationService {

    /** 验证码资源服务 */
    private final VerificationSourceService verificationSourceService;
    /** 缓存服务 */
    private final Cache cache;
    /** 系统设置服务（可选依赖） */
    private final ObjectProvider<SettingService> settingServiceProvider;

    /**
     * 创建校验
     *
     * @return 验证码参数
     */
    @Override
    public Map<String, Object> createVerification(VerificationEnums verificationEnums, String uuid) {

        if (uuid == null) {
            throw new ServiceException(ResultCode.ILLEGAL_REQUEST_ERROR);
        }

        //获取验证码配置
        VerificationDTO verificationDTO = verificationSourceService.getVerificationCache();

        List<VerificationSource> verificationResources = verificationDTO.getVerificationResources();
        List<VerificationSource> verificationSlider = verificationDTO.getVerificationSlider();


        Random random = new Random();
        //随机选择需要切的图下标
        int resourceNum = random.nextInt(verificationResources.size());
        //随机选择剪切模版下标
        int sliderNum = random.nextInt(verificationSlider.size());

        //随机选择需要切的图片地址
        String originalResource = verificationResources.get(resourceNum).getResource();
        //随机选择剪切模版图片地址
        String sliderResource = verificationSlider.get(sliderNum).getResource();
        // 干扰块
        String interfereResource = verificationSlider.get(sliderNum == verificationSlider.size() - 1 ?
                sliderNum - 1 : sliderNum + 1).getResource();

        try {
            VerificationSetting verificationSetting = getVerificationSetting();
            //获取缓存中的资源
            SerializableStream originalFile = getInputStream(originalResource);
            SerializableStream sliderFile = getInputStream(sliderResource);
            SerializableStream interfereSliderFile = verificationSetting.getInterfereNum() > 0 ? getInputStream(interfereResource) : null;
            //生成数据
            Map<String, Object> resultMap = SliderImageUtil.pictureTemplatesCut(
                    sliderFile, interfereSliderFile, originalFile,
                    verificationSetting.getWatermark(), verificationSetting.getInterfereNum());
            //生成验证参数 有效时间
            cache.put(cacheKey(verificationEnums, uuid), resultMap.get("randomX"), verificationSetting.getEffectiveTime());
            resultMap.put("key", cacheKey(verificationEnums, uuid));
            resultMap.put("effectiveTime", verificationSetting.getEffectiveTime());
            //移除横坐标移动距离
            resultMap.remove("randomX");
            return resultMap;
        } catch (ServiceException e) {
            throw e;
        } catch (Exception e) {
            log.error("生成验证码失败", e);
            throw new ServiceException(ResultCode.ERROR);
        }
    }

    /**
     * 预校验图片 用于前端回显
     *
     * @param xPos              X轴移动距离
     * @param verificationEnums 验证key
     * @return 验证是否成功
     */
    @Override
    public boolean preCheck(Integer xPos, String uuid, VerificationEnums verificationEnums) {
        Integer randomX = (Integer) cache.get(cacheKey(verificationEnums, uuid));
        if (randomX == null) {
            throw new ServiceException(ResultCode.VERIFICATION_CODE_INVALID);
        }
        log.debug("{}{}", randomX, xPos);
        VerificationSetting verificationSetting = getVerificationSetting();
        //验证结果正确 && 删除标记成功
        if (xPos != null
                && Math.abs(randomX - xPos) < verificationSetting.getFaultTolerant()
                && cache.remove(cacheKey(verificationEnums, uuid))) {
            //验证成功，则记录验证结果 验证有效时间与验证码创建有效时间一致
            cache.put(cacheResult(verificationEnums, uuid), true, verificationSetting.getEffectiveTime());
            return true;
        }
        cache.remove(cacheKey(verificationEnums, uuid));
        return false;
    }

    /**
     * 验证码校验
     *
     * @param uuid              用户标识
     * @param verificationEnums 验证key
     * @return 验证是否成功
     */
    @Override
    public boolean check(String uuid, VerificationEnums verificationEnums) {
        VerificationSetting verificationSetting = getVerificationSetting();
        // 本地 all-in-one 验收环境可通过配置跳过登录滑块，普通部署默认关闭。
        if (VerificationEnums.LOGIN.equals(verificationEnums)
                && Boolean.TRUE.equals(verificationSetting.getLoginBypassEnabled())) {
            return true;
        }
        //如果有校验标记，则返回校验结果
        if (Boolean.TRUE.equals(cache.remove(cacheResult(verificationEnums, uuid)))) {
            return true;
        }
        throw new ServiceException(ResultCode.VERIFICATION_CODE_INVALID);
    }

    /**
     * 生成缓存key 记录缓存需要验证的内容
     *
     * @param verificationEnums 验证码枚举
     * @param uuid              用户uuid
     * @return 缓存key
     */
    public static String cacheKey(VerificationEnums verificationEnums, String uuid) {
        return CachePrefix.VERIFICATION_KEY.getPrefix() + verificationEnums.name() + uuid;
    }

    /**
     * 生成缓存key 记录缓存验证的结果
     *
     * @param verificationEnums 验证码枚举
     * @param uuid              用户uuid
     * @return 缓存key
     */
    public static String cacheResult(VerificationEnums verificationEnums, String uuid) {
        return CachePrefix.VERIFICATION_RESULT.getPrefix() + verificationEnums.name() + uuid;
    }


    @Override
    public Boolean checkCreateVerification(String type, String filePath) {
        if (CharSequenceUtil.isBlank(type) || CharSequenceUtil.isBlank(filePath)) {
            throw new ServiceException(ResultCode.ILLEGAL_REQUEST_ERROR);
        }

        //获取验证码配置
        VerificationDTO verificationDTO = verificationSourceService.getVerificationCache();

        List<VerificationSource> verificationResources = verificationDTO.getVerificationResources();

        List<VerificationSource> verificationSlider = verificationDTO.getVerificationSlider();

        //随机选择需要切的图片地址
        String originalResource = verificationResources.get(0).getResource();
        //随机选择剪切模版图片地址
        String sliderResource = verificationSlider.get(0).getResource();


        if (VerificationSourceEnum.RESOURCE.name().equals(type)) {
            originalResource = filePath;
        } else if (VerificationSourceEnum.SLIDER.name().equals(type)) {
            sliderResource = filePath;
        }

        try {
            //获取缓存中的资源
            SerializableStream originalFile = getInputStream(originalResource);
            SerializableStream sliderFile = getInputStream(sliderResource);
            VerificationSetting verificationSetting = getVerificationSetting();
            //生成数据
            SliderImageUtil.pictureTemplatesCut(
                    sliderFile, sliderFile, originalFile,
                    verificationSetting.getWatermark(),
                    verificationSetting.getInterfereNum()
            );
        } catch (Exception e) {
            throw new ServiceException("当前图片不符合规则，请上传正确格式的图片！");
        }
        return true;
    }

    /**
     * 获取验证码设置（优先从系统设置读取，若未配置则使用默认设置）
     */
    private VerificationSetting getVerificationSetting() {
        SettingService settingService = settingServiceProvider == null ? null : settingServiceProvider.getIfAvailable();
        if (settingService != null) {
            try {
                Setting setting = settingService.get(SettingEnum.VERIFICATION_SETTING.name());
                if (setting != null && CharSequenceUtil.isNotBlank(setting.getSettingValue())) {
                    return JSONUtil.toBean(setting.getSettingValue(), VerificationSetting.class);
                }
            } catch (Exception e) {
                log.error("获取验证码系统设置失败，使用默认配置", e);
            }
        }
        return new VerificationSetting();
    }

    /**
     * 根据网络地址，获取源文件
     * 这里是将不可序列化的 InputStream 转为可序列化对象，存入 Redis 缓存
     *
     * @param originalResource 图片地址
     * @return 可序列化流对象
     */
    private SerializableStream getInputStream(String originalResource) throws Exception {
        Object object = cache.get(CachePrefix.VERIFICATION_IMAGE.getPrefix() + originalResource);
        if (object != null) {
            // SpringBoot3兼容性：处理JSONObject类型转换问题
            if (object instanceof cn.hutool.json.JSONObject) {
                cn.hutool.json.JSONObject jsonObject = (cn.hutool.json.JSONObject) object;
                String base64 = jsonObject.getStr("base64");
                if (base64 != null) {
                    SerializableStream stream = new SerializableStream();
                    stream.setBase64(base64);
                    return stream;
                }
            } else if (object instanceof SerializableStream) {
                return (SerializableStream) object;
            } else {
                log.warn("Unexpected cache object type: {}, clearing cache for key: {}",
                        object.getClass().getName(), CachePrefix.VERIFICATION_IMAGE.getPrefix() + originalResource);
                cache.remove(CachePrefix.VERIFICATION_IMAGE.getPrefix() + originalResource);
            }
        }
        if (StringUtils.isNotEmpty(originalResource)) {
            URL url = URI.create(originalResource).toURL();
            InputStream inputStream = url.openStream();
            SerializableStream serializableStream = new SerializableStream(inputStream);
            cache.put(CachePrefix.VERIFICATION_IMAGE.getPrefix() + originalResource, serializableStream);
            return serializableStream;
        }
        return null;
    }
}
