package cn.lili.modules.goods.support;

import org.springframework.context.ApplicationEvent;

/**
 * 主动补货由无货变有货的同步信号，仅供同一库存事务持久化通知事件。
 * @author Bulbasaur
 * @since 2026-11-22
 */
public class GoodsArrivalSignal extends ApplicationEvent {
    @io.swagger.v3.oas.annotations.media.Schema(description = "主动补货SKU，对应li_goods_sku.id，由可信库存入口发布")
    private final String skuId;
    /**
     * 创建同步信号。
     * @param source 库存组件
     * @param skuId 补货SKU
     */
    public GoodsArrivalSignal(Object source, String skuId) { super(source); this.skuId = skuId; }
    /**
     * 获取补货规格。
     * @return li_goods_sku.id
     */
    public String getSkuId() { return skuId; }
}
