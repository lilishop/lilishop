package cn.lili.modules.payment.kit;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import lombok.extern.slf4j.Slf4j;
import org.springframework.beans.factory.ListableBeanFactory;
import org.springframework.beans.factory.support.StaticListableBeanFactory;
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
 * <p>
 * 由于部分支付插件（如 {@code AliPayPlugin}）依赖 {@code PaymentService -> CashierSupport -> PaymentTransferSupport -> PaymentPluginRegistry}，
 * 注册中心在构造期仅持有 {@link ListableBeanFactory}，在首次路由查询时再延迟构建不可变插件索引快照，
 * 避免 Spring 启动阶段出现构造器循环依赖。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Slf4j
@Component
public class PaymentPluginRegistry {

    /** Spring 容器工厂，用于首次路由时延迟发现全部 Payment Bean */
    private final ListableBeanFactory beanFactory;

    /** 不可变支付插件索引快照（双重检查锁延迟初始化） */
    private volatile PluginSnapshot snapshot;

    /**
     * 构造支付插件注册中心。
     *
     * @param beanFactory Spring 容器 Bean 工厂
     */
    public PaymentPluginRegistry(ListableBeanFactory beanFactory) {
        this.beanFactory = beanFactory;
    }

    /**
     * 基于给定的插件映射直接构建注册中心，供单元测试与非容器场景使用。
     *
     * @param paymentBeans 支付插件映射（key 为 Bean 名，value 为插件实例）
     * @return 支付插件注册中心实例
     */
    public static PaymentPluginRegistry of(Map<String, Payment> paymentBeans) {
        Map<String, Object> raw = new LinkedHashMap<>();
        if (paymentBeans != null) {
            paymentBeans.forEach((beanName, plugin) -> {
                if (beanName != null && plugin != null) {
                    raw.put(beanName, plugin);
                }
            });
        }
        return new PaymentPluginRegistry(new StaticListableBeanFactory(raw));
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
        PluginSnapshot current = getSnapshot();
        String trimmed = paymentMethod.trim();
        Payment byCode = current.pluginsByCode().get(normalizeCode(trimmed));
        if (byCode != null) {
            return Optional.of(byCode);
        }
        Payment byBean = current.pluginsByBeanName().get(trimmed);
        if (byBean != null) {
            return Optional.of(byBean);
        }
        PaymentMethodEnum builtIn = PaymentMethodEnum.paymentNameOf(normalizeCode(trimmed));
        if (builtIn != null) {
            return Optional.ofNullable(current.pluginsByBeanName().get(builtIn.getPlugin()));
        }
        return Optional.empty();
    }

    /**
     * 返回当前已注册的全部支付渠道编码集合（含内置及第三方扩展渠道）。
     *
     * @return 不可变渠道编码集合
     */
    public Set<String> registeredCodes() {
        return getSnapshot().pluginsByCode().keySet();
    }

    /**
     * 返回全部已注册支付渠道的编码与展示名称映射。
     *
     * @return 不可变编码-名称映射
     */
    public Map<String, String> registeredDisplayNames() {
        return getSnapshot().displayNamesByCode();
    }

    /**
     * 延迟构建并缓存不可变插件索引快照。
     *
     * @return 插件索引快照
     */
    private PluginSnapshot getSnapshot() {
        PluginSnapshot current = this.snapshot;
        if (current != null) {
            return current;
        }
        synchronized (this) {
            if (this.snapshot == null) {
                Map<String, Payment> paymentBeans = beanFactory != null
                        ? beanFactory.getBeansOfType(Payment.class)
                        : Collections.emptyMap();
                this.snapshot = buildSnapshot(paymentBeans);
            }
            return this.snapshot;
        }
    }

    /**
     * 将发现的支付插件构建为只读索引快照。
     *
     * @param paymentBeans 容器中发现的全部支付插件
     * @return 只读插件快照
     */
    private PluginSnapshot buildSnapshot(Map<String, Payment> paymentBeans) {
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

        return new PluginSnapshot(
                Collections.unmodifiableMap(codeMap),
                Collections.unmodifiableMap(beanMap),
                Collections.unmodifiableMap(nameMap)
        );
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

    /**
     * 不可变支付插件索引快照。
     *
     * @param pluginsByCode      按大写渠道编码索引的插件表
     * @param pluginsByBeanName  按 Spring Bean 名索引的插件表
     * @param displayNamesByCode 按大写渠道编码索引的展示名表
     * @author Bulbasaur
     * @since 2026-12-05
     */
    private record PluginSnapshot(Map<String, Payment> pluginsByCode,
                                  Map<String, Payment> pluginsByBeanName,
                                  Map<String, String> displayNamesByCode) {
    }
}
