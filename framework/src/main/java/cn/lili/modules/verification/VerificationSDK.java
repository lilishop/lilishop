package cn.lili.modules.verification;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

/**
 * 验证码sdk
 *
 * @author Chopper
 * @version v4.0
 * @since 2020/11/17 15:43
 */
@Component
@RequiredArgsConstructor
public class VerificationSDK {

    /** 缓存服务 */
    private final Cache cache;

    /**
     * 生成一个token 用于获取校验中心的验证码逻辑
     *
     * @return
     */
    public boolean checked(String verificationKey, String uuid) {
        //生成校验KEY，在验证码服务做记录
        String key = CachePrefix.VERIFICATION_KEY.getPrefix() + verificationKey;
        cache.get(key);
        return true;
    }


}
