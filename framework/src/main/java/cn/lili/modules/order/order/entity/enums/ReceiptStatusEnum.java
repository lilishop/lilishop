package cn.lili.modules.order.order.entity.enums;

/**
 * 发票状态枚举，兼容原有 0-未开票 / 1-已开票 数值，扩展电子发票异步开票、失败与冲红状态。
 * 允许状态转换：
 * 0(未开票) -> 1(手动上传已开票) 或 2(电子发票开票中)；
 * 2(开票中) -> 1(开票完成) 或 3(开票失败)；
 * 3(开票失败) -> 2(重推开具中) 或 1(手动兜底已开票)；
 * 1(已开票) -> 4(已冲红)。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
public enum ReceiptStatusEnum {

    /** 未开票 */
    UNINVOICED(0, "未开票"),

    /** 已开票 */
    INVOICED(1, "已开票"),

    /** 开票中（已提交百望异步开具，等待税局出票） */
    INVOICING(2, "开票中"),

    /** 开票失败（可修改/排查后重推开具） */
    FAILED(3, "开票失败"),

    /** 已冲红（已提交百望快捷冲红） */
    RED_FLUSHED(4, "已冲红");

    /** 数据库存储状态值，对应 li_receipt.receipt_status */
    private final int code;

    /** 状态中文描述 */
    private final String description;

    ReceiptStatusEnum(int code, String description) {
        this.code = code;
        this.description = description;
    }

    /**
     * 获取状态编码。
     *
     * @return 状态编码
     */
    public int getCode() {
        return code;
    }

    /**
     * 获取状态中文描述。
     *
     * @return 状态中文描述
     */
    public String getDescription() {
        return description;
    }
}
