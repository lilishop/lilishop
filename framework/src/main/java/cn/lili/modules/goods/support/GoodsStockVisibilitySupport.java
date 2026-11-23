package cn.lili.modules.goods.support;

import cn.hutool.json.JSONUtil;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

/**
 * 前台商城有货展示策略，复用商品设置及其缓存失效，SQL过滤必须在分页、计数和筛选聚合前执行。
 * 普通SKU按数据库库存大于0判断；预约商品的quantity固定为0，继续走原时段规则，不能被误隐藏。
 * 本组件仅由买家商品列表及搜索调用，后台、订单及商品详情不使用此展示策略。
 * @author Bulbasaur
 * @since 2026-11-23
 */
@Component
@RequiredArgsConstructor
public class GoodsStockVisibilitySupport {
    private final SettingService settingService;

    /**
     * 读取缓存中的商品设置，缺失或旧JSON未包含字段时默认关闭；不额外维护本地缓存。
     * @return 是否启用有货展示
     */
    public boolean onlyInStock() {
        var setting = settingService.get(SettingEnum.GOODS_SETTING.name());
        if (setting == null || setting.getSettingValue() == null || setting.getSettingValue().isBlank()) { return false; }
        Object value = JSONUtil.parseObj(setting.getSettingValue()).get("onlyInStock");
        return Boolean.TRUE.equals(value) || value instanceof String text && "true".equalsIgnoreCase(text.trim());
    }

    /**
     * 为前台SKU查询追加库存条件，空别名用于SKU基础列表，gs用于搜索及筛选聚合。
     * @param query 查询构造器
     * @param alias 仅允许内部固定别名空串或gs，禁止拼接客户端字段
     */
    public void applySku(QueryWrapper<?> query, String alias) {
        if (!"".equals(alias) && !"gs".equals(alias)) { throw new IllegalArgumentException("不支持的SKU查询别名"); }
        if (!onlyInStock()) { return; }
        String prefix = alias.isEmpty() ? "" : alias + ".";
        query.and(w -> w.eq(prefix + "goods_type", "APPOINTMENT_GOODS").or().gt(prefix + "quantity", 0));
    }

    /**
     * SPU列表按是否存在可展示的有货SKU筛选，避免其他规格或下架SKU的库存使缺货商品错误出现。
     * @param query li_goods基础查询构造器
     */
    public void applyGoods(QueryWrapper<?> query) {
        if (!onlyInStock()) { return; }
        query.apply("""
            EXISTS (SELECT 1 FROM li_goods_sku visible_sku
              WHERE visible_sku.goods_id=li_goods.id AND visible_sku.delete_flag=0
                AND visible_sku.market_enable='UPPER' AND visible_sku.auth_flag='PASS'
                AND (visible_sku.goods_type='APPOINTMENT_GOODS' OR visible_sku.quantity > 0))
            """);
    }
}
