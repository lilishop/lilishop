package cn.lili.modules.system.serviceimpl;

import cn.hutool.json.JSONObject;
import cn.hutool.json.JSONUtil;
import cn.lili.cache.Cache;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.distribution.support.DistributionSettingSupport;
import cn.lili.modules.im.service.ImImageStorageSettings;
import cn.lili.modules.member.service.PaidMemberService;
import cn.lili.modules.payment.support.PaymentSuccessSettings;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.*;
import cn.lili.modules.system.entity.dto.connect.*;
import cn.lili.modules.system.entity.dto.payment.*;
import cn.lili.modules.system.entity.dto.payment.dto.PaymentSupportForm;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingConfigService;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wxchannels.entity.dto.WxChannelsSetting;
import jakarta.validation.Validator;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.Collections;

/**
 * 系统配置应用服务，统一处理配置读取、类型转换、业务校验和保存。
 * 底层 SettingService 负责配置持久化及缓存失效，本服务协调付费会员、分销等专用业务规则，避免循环依赖。
 *
 * @author Bulbasaur
 * @since 2026-11-05
 */
@Service
@RequiredArgsConstructor
public class SettingConfigServiceImpl implements SettingConfigService {

    /** 系统设置存储服务 */
    private final SettingService settingService;
    /** Bean 校验器 */
    private final Validator validator;
    /** 付费会员服务 */
    private final PaidMemberService paidMemberService;
    /** 缓存服务 */
    private final Cache<String> cache;
    /** 分销设置支持组件 */
    private final DistributionSettingSupport distributionSettingSupport;
    /** IM 图片存储设置校验组件 */
    private final ImImageStorageSettings imImageStorageSettings;
    /** 支付成功页设置支持组件 */
    private final PaymentSuccessSettings paymentSuccessSettings;

    /**
     * 保存前统一执行配置转换及校验；付费会员委托专用业务服务，其他配置复用现有存储与缓存失效。
     *
     * @param settingEnum 配置类型，对应 li_setting.id
     * @param configValue 提交的配置 JSON
     */
    @Override
    public void saveConfig(SettingEnum settingEnum, String configValue) {
        if (settingEnum == SettingEnum.PAID_MEMBER_SETTING) {
            paidMemberService.saveConfig(JSONUtil.toBean(configValue, PaidMemberSetting.class));
            return;
        }
        //获取系统配置
        Setting setting = settingService.getById(settingEnum.name());
        if (setting == null) {
            setting = new Setting();
            setting.setId(settingEnum.name());
        }
        // 商品设置合并旧字段，旧版客户端不提交新开关时不能意外重置运营配置。
        if (settingEnum == SettingEnum.GOODS_SETTING) {
            configValue = normalizeGoodsSetting(configValue, setting.getSettingValue());
        }
        // 安全设置合并旧字段并校验令牌有效期与刷新令牌约束，避免绕过前端提交非法时长
        if (settingEnum == SettingEnum.SECURITY_SETTING) {
            configValue = normalizeSecuritySetting(configValue, setting.getSettingValue());
        }
        //特殊配置过滤
        configValue = filter(settingEnum, configValue);

        setting.setSettingValue(configValue);
        settingService.saveUpdate(setting);
    }

    /**
     * 按配置类型返回对应 DTO，未配置时提供原有默认值；历史配置读取不执行保存约束。
     *
     * @param settingEnum 配置类型，对应 li_setting.id
     * @return 对应配置 DTO
     * @throws ServiceException 不支持的配置类型
     */
    @Override
    public Object getConfig(SettingEnum settingEnum) {
        cache.remove(settingEnum.name());
        Setting setting = settingService.get(settingEnum.name());
        switch (settingEnum) {
            case BASE_SETTING:
                return setting == null ?
                        new BaseSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), BaseSetting.class);
            case WITHDRAWAL_SETTING:
                return setting == null ?
                        new WithdrawalSetting() :
                        parseSetting(setting.getSettingValue(), WithdrawalSetting.class);
            case DISTRIBUTION_SETTING:
                return distributionSettingSupport.getSetting();
            case EMAIL_SETTING:
                return setting == null ?
                        new EmailSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), EmailSetting.class);
            case GOODS_SETTING:
                return setting == null ?
                        new GoodsSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), GoodsSetting.class);
            case LOGISTICS_SETTING:
                return setting == null ?
                        new LogisticsSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), LogisticsSetting.class);
            case ORDER_SETTING:
                return setting == null ?
                        new OrderSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), OrderSetting.class);
            case PAYMENT_SUCCESS_SETTING:
                return paymentSuccessSettings.read();
            case OSS_SETTING:
                return setting == null ?
                        new OssSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), OssSetting.class);
            case SMS_SETTING:
                return setting == null ?
                        new SmsSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), SmsSetting.class);
            case POINT_SETTING:
                return setting == null ?
                        new PointSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), PointSetting.class);
            case QQ_CONNECT:
                return setting == null ?
                        new QQConnectSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), QQConnectSetting.class);
            case CONNECT_SETTING:
                return setting == null ?
                        new ConnectSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), ConnectSetting.class);
            case PAYMENT_SUPPORT:
                return setting == null ?
                        new PaymentSupportSetting(new PaymentSupportForm()) :
                        JSONUtil.toBean(setting.getSettingValue(), PaymentSupportSetting.class);
            case ALIPAY_PAYMENT:
                return setting == null ?
                        new AlipayPaymentSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), AlipayPaymentSetting.class);
            case WECHAT_CONNECT:
                return setting == null ?
                        new WechatConnectSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), WechatConnectSetting.class);
            case WECHAT_OFFICIAL_ACCOUNT_SETTING:
                return setting == null ?
                        new WechatOfficialAccountSetting() :
                        parseSetting(setting.getSettingValue(), WechatOfficialAccountSetting.class);
            case WECHAT_PAYMENT:
                return setting == null ?
                        new WechatPaymentSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), WechatPaymentSetting.class);
            case SECKILL_SETTING:
                return setting == null ?
                        new SeckillSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), SeckillSetting.class);
            case EXPERIENCE_SETTING:
                return setting == null ?
                        new ExperienceSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), ExperienceSetting.class);
            case IM_SETTING:
                return setting == null ?
                        new ImSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), ImSetting.class);
            case HOT_WORDS:
                return setting == null ?
                        new HotWordsSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), HotWordsSetting.class);
            case WX_CHANNELS:
                return setting == null ?
                        new WxChannelsSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), WxChannelsSetting.class);
            case LIVE_SETTING:
                return setting == null ?
                        new LiveSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), LiveSetting.class);
            case VERIFICATION_SETTING:
                return setting == null ?
                        new VerificationSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), VerificationSetting.class);
            case SECURITY_SETTING:
                return setting == null ?
                        new SecuritySetting() :
                        JSONUtil.toBean(setting.getSettingValue(), SecuritySetting.class);
            case THEME_SETTING:
                return setting == null ?
                        new ThemeSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), ThemeSetting.class);
            case CATEGORY_PAGE_SETTING:
                return setting == null ?
                        new CategoryPageSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), CategoryPageSetting.class);
            case PAID_MEMBER_SETTING:
                return paidMemberService.config();
            case SENSITIVE_WORDS_SETTING:
                return setting == null ?
                        new SensitiveWordsSetting() :
                        JSONUtil.toBean(setting.getSettingValue(), SensitiveWordsSetting.class);
            case ELECTRONIC_INVOICE_SETTING:
                return setting == null ?
                        new ElectronicInvoiceSetting() :
                        parseSetting(setting.getSettingValue(), ElectronicInvoiceSetting.class);
            default:
                throw new ServiceException(ResultCode.SETTING_NOT_TO_SET);
        }
    }

    /**
     * 合并商品设置并严格校验有货展示开关，兼容旧客户端的true/false字符串且保留未提交字段。
     *
     * @param submitted 本次提交JSON
     * @param previous  已保存JSON或空
     * @return 保留原设置、开关为布尔类型的JSON
     * @throws ServiceException 开关类型不合法或JSON无效
     */
    private String normalizeGoodsSetting(String submitted, String previous) {
        try {
            JSONObject merged = previous == null || previous.isBlank() ? new JSONObject() : JSONUtil.parseObj(previous);
            merged.putAll(JSONUtil.parseObj(submitted));
            Object value = merged.get("onlyInStock");
            if (value == null) {
                merged.set("onlyInStock", false);
            } else if (value instanceof Boolean) {
                merged.set("onlyInStock", value);
            } else if (value instanceof String text && ("true".equalsIgnoreCase(text.trim()) || "false".equalsIgnoreCase(text.trim()))) {
                merged.set("onlyInStock", Boolean.parseBoolean(text.trim()));
            } else {
                throw new ServiceException("仅展示有货商品必须为开启或关闭");
            }
            return merged.toString();
        } catch (ServiceException e) {
            throw e;
        } catch (RuntimeException e) {
            throw new ServiceException("商品设置格式不正确");
        }
    }

    /**
     * 对配置进行过滤
     *
     * @param settingEnum 配置类型
     * @param configValue 提交的配置 JSON
     * @return 已完成业务规则处理的配置 JSON
     */
    private String filter(SettingEnum settingEnum, String configValue) {
        if (settingEnum == SettingEnum.PAYMENT_SUCCESS_SETTING) {
            return paymentSuccessSettings.normalize(configValue);
        }
        if (settingEnum == SettingEnum.IM_SETTING) {
            ImSetting imSetting = JSONUtil.toBean(configValue, ImSetting.class);
            imImageStorageSettings.validate(imSetting);
            configValue = JSONUtil.toJsonStr(imSetting);
        }
        if (settingEnum.equals(SettingEnum.POINT_SETTING)) {
            PointSetting pointSetting = JSONUtil.toBean(configValue, PointSetting.class);
            if (pointSetting.getPointSettingItems() != null && !pointSetting.getPointSettingItems().isEmpty()) {
                Collections.sort(pointSetting.getPointSettingItems());
                if (pointSetting.getPointSettingItems().size() > 4) {
                    pointSetting.setPointSettingItems(pointSetting.getPointSettingItems().subList(0, 4));
                }
            }
            configValue = JSONUtil.toJsonStr(pointSetting);
        }
        if (settingEnum.equals(SettingEnum.DISTRIBUTION_SETTING)) {
            DistributionSetting distributionSetting = JSONUtil.toBean(configValue, DistributionSetting.class);
            distributionSettingSupport.normalize(distributionSetting);
            configValue = JSONUtil.toJsonStr(distributionSetting);
        }
        if (settingEnum.equals(SettingEnum.WITHDRAWAL_SETTING)) {
            configValue = validatedSetting(configValue, WithdrawalSetting.class);
        }
        if (settingEnum.equals(SettingEnum.WECHAT_OFFICIAL_ACCOUNT_SETTING)) {
            configValue = validatedSetting(configValue, WechatOfficialAccountSetting.class);
        }
        if (settingEnum.equals(SettingEnum.ELECTRONIC_INVOICE_SETTING)) {
            configValue = normalizeElectronicInvoiceSetting(configValue);
        }
        return configValue;
    }

    /**
     * 合并并校验安全设置，保留未提交字段并强制校验各端访问令牌及刷新令牌有效期的正整数与大小关系约束。
     *
     * @param submitted 本次提交 JSON
     * @param previous  已保存 JSON 或空
     * @return 规范化后的安全设置 JSON
     * @throws ServiceException 字段格式不合法或刷新令牌短于访问令牌
     */
    private String normalizeSecuritySetting(String submitted, String previous) {
        try {
            JSONObject merged = previous == null || previous.isBlank() ? new JSONObject() : JSONUtil.parseObj(previous);
            merged.putAll(JSONUtil.parseObj(submitted));
            SecuritySetting securitySetting = parseSetting(merged.toString(), SecuritySetting.class);
            if (securitySetting.getSensitiveLevel() == null
                    || securitySetting.getSensitiveLevel() < 0
                    || securitySetting.getSensitiveLevel() > 2) {
                throw new ServiceException("数据脱敏级别仅支持 0、1 或 2");
            }
            if (securitySetting.getBuyerTokenExpireTime() == null || securitySetting.getBuyerTokenExpireTime() < 1) {
                throw new ServiceException("买家端Token有效期必须为大于0的整数（分钟）");
            }
            if (securitySetting.getBuyerRefreshTokenExpireTime() == null || securitySetting.getBuyerRefreshTokenExpireTime() < 1) {
                throw new ServiceException("买家端刷新令牌有效期必须为大于0的整数（分钟）");
            }
            if (securitySetting.getBuyerRefreshTokenExpireTime() < securitySetting.getBuyerTokenExpireTime()) {
                throw new ServiceException("买家端刷新令牌有效期不能短于访问令牌有效期");
            }
            if (securitySetting.getManagerTokenExpireTime() == null || securitySetting.getManagerTokenExpireTime() < 1) {
                throw new ServiceException("管理/商家端Token有效期必须为大于0的整数（分钟）");
            }
            if (securitySetting.getManagerRefreshTokenExpireTime() == null || securitySetting.getManagerRefreshTokenExpireTime() < 1) {
                throw new ServiceException("管理/商家端刷新令牌有效期必须为大于0的整数（分钟）");
            }
            if (securitySetting.getManagerRefreshTokenExpireTime() < securitySetting.getManagerTokenExpireTime()) {
                throw new ServiceException("管理/商家端刷新令牌有效期不能短于访问令牌有效期");
            }
            if (securitySetting.getPasswordMaxRetry() == null || securitySetting.getPasswordMaxRetry() < 1) {
                securitySetting.setPasswordMaxRetry(5);
            }
            if (securitySetting.getPasswordLockMinutes() == null || securitySetting.getPasswordLockMinutes() < 1) {
                securitySetting.setPasswordLockMinutes(30L);
            }
            if (securitySetting.getIsDemoSite() == null) {
                securitySetting.setIsDemoSite(Boolean.FALSE);
            }
            return JSONUtil.toJsonStr(securitySetting);
        } catch (ServiceException e) {
            throw e;
        } catch (RuntimeException e) {
            throw new ServiceException("安全设置格式不正确");
        }
    }

    /**
     * 校验并规范化百望电子发票系统配置；开启状态要求核心鉴权参数和销方税号完整，并在保存后清除旧 Token 缓存。
     *
     * @param configValue 提交的配置 JSON
     * @return 规范化后的配置 JSON
     * @throws ServiceException 开启电子发票但必填参数缺失或税率格式非法
     */
    private String normalizeElectronicInvoiceSetting(String configValue) {
        ElectronicInvoiceSetting invoiceSetting = parseSetting(configValue, ElectronicInvoiceSetting.class);
        if (invoiceSetting.getEnabled() == null) {
            invoiceSetting.setEnabled(Boolean.FALSE);
        }
        if (isBlank(invoiceSetting.getIssuerMode())) {
            invoiceSetting.setIssuerMode("STORE");
        } else {
            String normalizedMode = invoiceSetting.getIssuerMode().trim().toUpperCase();
            if (!"STORE".equals(normalizedMode) && !"PLATFORM".equals(normalizedMode)) {
                throw new ServiceException("电子开票主体模式仅支持 STORE（商家电子开票）或 PLATFORM（平台电子开票）");
            }
            invoiceSetting.setIssuerMode(normalizedMode);
        }
        if (invoiceSetting.getGatewayUrl() == null || invoiceSetting.getGatewayUrl().isBlank()) {
            invoiceSetting.setGatewayUrl("https://sandbox-openapi.baiwang.com/router/rest");
        }
        if (invoiceSetting.getDefaultTaxRate() == null || invoiceSetting.getDefaultTaxRate().isBlank()) {
            invoiceSetting.setDefaultTaxRate("0.13");
        }
        if (Boolean.TRUE.equals(invoiceSetting.getEnabled())) {
            if (isBlank(invoiceSetting.getAppKey())
                    || isBlank(invoiceSetting.getAppSecret())
                    || isBlank(invoiceSetting.getUsername())
                    || isBlank(invoiceSetting.getPassword())
                    || isBlank(invoiceSetting.getUserSalt())
                    || isBlank(invoiceSetting.getTaxNo())) {
                throw new ServiceException("开启百望电子发票时，appKey、appSecret、用户名、密码、用户盐值和销方税号不能为空");
            }
        }
        // 配置变更后主动清理百望 Token 缓存，避免继续使用旧账号或旧环境令牌
        cache.remove("INVOICE:BAIWANG:ACCESS_TOKEN");
        cache.remove("INVOICE:BAIWANG:REFRESH_TOKEN");
        return JSONUtil.toJsonStr(invoiceSetting);
    }

    /**
     * 判断字符串是否为空白。
     *
     * @param value 待检查文本
     * @return 为 null 或全空白返回 true
     */
    private boolean isBlank(String value) {
        return value == null || value.isBlank();
    }

    /**
     * 将平面配置转换为指定 DTO，统一兼容旧配置中的空串、字符串 null 和首尾空格。
     * 只用于提现及公众号设置，其他设置的数组、嵌套对象与富文本处理保持原有规则。
     *
     * @param configValue 配置 JSON
     * @param type        配置 DTO 类型，字段定义决定数字、布尔值和文本的最终类型
     * @param <T>         配置 DTO 类型
     * @return 完成类型转换的配置对象；读取历史配置时不执行保存约束
     */
    private <T> T parseSetting(String configValue, Class<T> type) {
        JSONObject json = JSONUtil.parseObj(configValue);
        json.replaceAll((key, value) -> value instanceof String ? ((String) value).trim() : value);
        json.entrySet().removeIf(entry -> entry.getValue() == null || "".equals(entry.getValue()) || "null".equals(entry.getValue()));
        try {
            return json.toBean(type);
        } catch (RuntimeException e) {
            throw new ServiceException("配置字段类型不正确");
        }
    }

    /**
     * 保存前统一转换类型并执行 DTO 的声明式校验，禁止绕过前端提交非法配置。
     *
     * @param configValue 配置 JSON
     * @param type        含校验约束的配置 DTO 类型
     * @param <T>         配置 DTO 类型
     * @return 按 DTO 字段类型序列化的配置 JSON
     * @throws ServiceException 配置类型或业务约束不合法
     */
    private <T> String validatedSetting(String configValue, Class<T> type) {
        T config = parseSetting(configValue, type);
        var violations = validator.validate(config);
        if (!violations.isEmpty()) {
            throw new ServiceException(violations.iterator().next().getMessage());
        }
        return JSONUtil.toJsonStr(config);
    }
}
