package cn.lili.modules.payment.kit;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

/**
 * 支付插件 SPI 注册中心。
 * <p>
 * 自动收集 Spring 容器内全部 {@link Payment} Bean（含内置渠道与外部 Starter 扩展渠道），
 * 按渠道编码（如 {@code WECHAT}、{@code ALIPAY}、{@code STRIPE}）大小写无关路由，
 * 解除收银台、退款、查单、关单与打款对 {@link PaymentMethodEnum} 静态枚举的硬编码绑定。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Slf4j
@Component
public class PaymentPluginRegistry {

    /** 按大写渠道编码索引的支付插件表 */
    private final Map<String, Payment> pluginsByCode;
    /** 按 Spring Bean 名索引的支付插件表（兼容旧插件名调用） */
    private final Map<String, Payment> pluginsByBeanName;
    /** 按大写渠道编码索引的展示名称表 */
    private final Map<String, String> displayNamesByCode;

    /**
     * 构造支付插件注册中心。
     *
     * @param paymentBeans 容器中自动发现的全部 {@link Payment} Bean（key 为 Bean 名称）
     */
    public PaymentPluginRegistry(Map<String, Payment> paymentBeans) {
        Map<String, Payment> codeMap = new LinkedHashMap<>();
        Map<String, Payment> beanMap = new LinkedHashMap<>();
        Map<String, String> nameMap = new LinkedHashMap<>();

        if (paymentBeans != null) {
            for (Map.Entry<String, Payment> entry : paymentBeans.entrySet()) {
                String beanName = entry.getKey();
                Payment plugin = entry.getValue();
                if (plugin == null) {
                    continue;
                }
                if (CharSequenceUtil.isNotBlank(beanName)) {
                    beanMap.put(beanName, plugin);
                }

                String resolvedCode = resolveChannelCode(beanName, plugin);
                if (CharSequenceUtil.isBlank(resolvedCode)) {
                    continue;
                }
                Payment previous = codeMap.put(resolvedCode, plugin);
                if (previous != null) {
                    log.info("支付渠道 [{}] 已被插件 {} 覆盖（原插件: {}）",
                            resolvedCode, plugin.getClass().getName(), previous.getClass().getName());
                }
                nameMap.put(resolvedCode, resolveDisplayName(resolvedCode, plugin));
            }
        }

        this.pluginsByCode = Collections.unmodifiableMap(codeMap);
        this.pluginsByBeanName = Collections.unmodifiableMap(beanMap);
        this.displayNamesByCode = Collections.unmodifiableMap(nameMap);
    }

    /**
     * 按渠道编码或插件 Bean 名获取支付插件，未注册时抛出 {@link ResultCode#PAY_NOT_SUPPORT}。
     *
     * @param paymentMethod 支付渠道编码（如 WECHAT、STRIPE）或插件 Bean 名
     * @return 匹配的支付插件
     */
    public Payment require(String paymentMethod) {
        return find(paymentMethod)
                .orElseThrow(() -> new ServiceException(ResultCode.PAY_NOT_SUPPORT));
    }

    /**
     * 按内置支付方式枚举获取支付插件，枚举为空或未注册时抛出 {@link ResultCode#PAY_NOT_SUPPORT}。
     *
     * @param paymentMethodEnum 内置支付方式枚举
     * @return 匹配的支付插件
     */
    public Payment require(PaymentMethodEnum paymentMethodEnum) {
        if (paymentMethodEnum == null) {
            throw new ServiceException(ResultCode.PAY_NOT_SUPPORT);
        }
        return require(paymentMethodEnum.name());
    }

    /**
     * 按渠道编码或插件 Bean 名查找支付插件。
     *
     * @param paymentMethod 支付渠道编码或插件 Bean 名
     * @return 匹配的支付插件 Optional
     */
    public Optional<Payment> find(String paymentMethod) {
        if (CharSequenceUtil.isBlank(paymentMethod)) {
            return Optional.empty();
        }
        String trimmed = paymentMethod.trim();
        Payment byCode = pluginsByCode.get(normalizeCode(trimmed));
        if (byCode != null) {
            return Optional.of(byCode);
        }
        Payment byBean = pluginsByBeanName.get(trimmed);
        if (byBean != null) {
            return Optional.of(byBean);
        }
        PaymentMethodEnum builtIn = PaymentMethodEnum.paymentNameOf(normalizeCode(trimmed));
        if (builtIn != null) {
            return Optional.ofNullable(pluginsByBeanName.get(builtIn.getPlugin()));
        }
        return Optional.empty();
    }

    /**
     * 返回当前已注册的全部支付渠道编码集合（含内置及第三方扩展渠道）。
     *
     * @return 不可变渠道编码集合
     */
    public Set<String> registeredCodes() {
        return pluginsByCode.keySet();
    }

    /**
     * 返回全部已注册支付渠道的编码与展示名称映射。
     *
     * @return 不可变编码-名称映射
     */
    public Map<String, String> registeredDisplayNames() {
        return displayNamesByCode;
    }

    /**
     * 归一化支付渠道编码：优先读取 {@link Payment#paymentCode()}，其次匹配内置 {@link PaymentMethodEnum} 的插件 Bean 名，
     * 最后兜底使用 Bean 名。
     *
     * @param beanName Spring Bean 名
     * @param plugin   支付插件实例
     * @return 大写归一化渠道编码
     */
    private String resolveChannelCode(String beanName, Payment plugin) {
        String explicit = plugin.paymentCode();
        if (CharSequenceUtil.isNotBlank(explicit)) {
            return normalizeCode(explicit);
        }
        if (CharSequenceUtil.isNotBlank(beanName)) {
            for (PaymentMethodEnum builtIn : PaymentMethodEnum.values()) {
                if (builtIn.getPlugin().equals(beanName)) {
                    return builtIn.name();
                }
            }
            return normalizeCode(beanName);
        }
        return "";
    }

    /**
     * 解析支付渠道展示名称：优先使用插件自定义展示名，其次回退内置枚举中文名或渠道编码。
     *
     * @param code   大写渠道编码
     * @param plugin 支付插件实例
     * @return 展示名称
     */
    private String resolveDisplayName(String code, Payment plugin) {
        String custom = plugin.paymentDisplayName();
        if (CharSequenceUtil.isNotBlank(custom)) {
            return custom.trim();
        }
        PaymentMethodEnum builtIn = PaymentMethodEnum.paymentNameOf(code);
        return builtIn != null ? builtIn.paymentName() : code;
    }

    /**
     * 归一化渠道编码为去空白的大写字符串。
     *
     * @param code 原始渠道编码
     * @return 归一化编码
     */
    private String normalizeCode(String code) {
        return CharSequenceUtil.trim(CharSequenceUtil.nullToEmpty(code)).toUpperCase(Locale.ROOT);
    }
}
