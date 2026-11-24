package cn.lili.modules.stock.entity.enums;

/**
 * 库存流水变动类型枚举
 *
 * @author Bulbasaur
 * @since 2026-11-12
 */
public enum StockFlowTypeEnum {

    PROCUREMENT_INBOUND("采购入库"),

    STOCK_OUTBOUND("手工出库"),

    DAMAGE("商品报损"),

    INVENTORY_COUNT("盘点调整"),

    MANUAL_ADJUST("手工调整"),

    ORDER_PAID("订单销售"),

    ORDER_CANCEL("订单取消回滚"),

    /**
     * 商品中奖时预留一件，领奖及发货不再重复扣减。
     */
    LOTTERY_RESERVE("抽奖奖品预留"),

    /**
     * 中奖后14天未填地址归还商品库存，不恢复次数和奖池名额。
     */
    LOTTERY_EXPIRE("抽奖领奖过期归还");

    private final String description;

    StockFlowTypeEnum(String description) {
        this.description = description;
    }

    public String getDescription() {
        return description;
    }
}
