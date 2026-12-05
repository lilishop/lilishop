package cn.lili.modules.search.spi;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

/**
 * 商品搜索引擎 SPI 注册中心。
 * <p>
 * 自动发现 Spring 容器内所有 {@link GoodsSearchEngine} 实现，根据 {@code lili.search.engine} 配置路由当前激活引擎，
 * 并统一提供索引同步与删除转发入口。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
@Slf4j
@Component
public class GoodsSearchEngineRegistry {

    /** 内置默认引擎名称 */
    public static final String DEFAULT_ENGINE = "mysql";

    /** 商品搜索引擎选型配置 */
    private final GoodsSearchProperties properties;
    /** 已注册的搜索引擎表（key: 小写引擎名称） */
    private final Map<String, GoodsSearchEngine> engines;

    /**
     * 构造商品搜索引擎 SPI 注册中心。
     *
     * @param properties 引擎选型配置
     * @param engineList 自动发现的全部 {@link GoodsSearchEngine} Bean
     */
    public GoodsSearchEngineRegistry(GoodsSearchProperties properties, List<GoodsSearchEngine> engineList) {
        this.properties = properties != null ? properties : new GoodsSearchProperties();
        Map<String, GoodsSearchEngine> registry = new LinkedHashMap<>();
        if (engineList != null) {
            for (GoodsSearchEngine engine : engineList) {
                if (engine == null || CharSequenceUtil.isBlank(engine.engineName())) {
                    continue;
                }
                String key = normalizeName(engine.engineName());
                GoodsSearchEngine previous = registry.put(key, engine);
                if (previous != null) {
                    log.info("商品搜索引擎 [{}] 已被 {} 覆盖（原实现: {}）",
                            key, engine.getClass().getName(), previous.getClass().getName());
                }
            }
        }
        this.engines = Collections.unmodifiableMap(registry);
    }

    /**
     * 获取当前配置激活的商品搜索引擎实例。
     *
     * @return 当前激活的 {@link GoodsSearchEngine}
     */
    public GoodsSearchEngine activeEngine() {
        String configured = normalizeName(properties.getEngine());
        String target = CharSequenceUtil.isBlank(configured) ? DEFAULT_ENGINE : configured;
        GoodsSearchEngine engine = engines.get(target);
        if (engine == null) {
            throw new ServiceException(ResultCode.ERROR, "未找到已注册的商品搜索引擎: " + target);
        }
        return engine;
    }

    /**
     * 按引擎名称查找已注册的搜索引擎。
     *
     * @param engineName 引擎名称
     * @return 引擎 Optional
     */
    public Optional<GoodsSearchEngine> findEngine(String engineName) {
        if (CharSequenceUtil.isBlank(engineName)) {
            return Optional.empty();
        }
        return Optional.ofNullable(engines.get(normalizeName(engineName)));
    }

    /**
     * 返回所有已注册的商品搜索引擎名称集合。
     *
     * @return 不可变引擎名称集合
     */
    public Set<String> registeredEngines() {
        return engines.keySet();
    }

    /**
     * 将单条商品索引同步至当前激活搜索引擎。
     *
     * @param goodsIndex 商品索引文档
     */
    public void syncIndex(GoodsIndex goodsIndex) {
        activeEngine().indexGoods(goodsIndex);
    }

    /**
     * 从当前激活搜索引擎删除指定 SKU 索引。
     *
     * @param skuId SKU ID
     */
    public void syncDelete(String skuId) {
        activeEngine().deleteGoods(skuId);
    }

    /**
     * 归一化引擎名称为去空白小写字符串。
     *
     * @param name 原始名称
     * @return 归一化名称
     */
    private String normalizeName(String name) {
        return CharSequenceUtil.trim(CharSequenceUtil.nullToEmpty(name)).toLowerCase(Locale.ROOT);
    }
}
