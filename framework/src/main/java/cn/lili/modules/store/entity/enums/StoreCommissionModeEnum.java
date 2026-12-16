package cn.lili.modules.store.entity.enums;

import cn.hutool.core.text.CharSequenceUtil;

/**
 * 店铺平台交易佣金收取方式枚举。
 * 决定下单时平台交易佣金按商品末级分类比例计算，还是按店铺统一比例覆盖计算；
 * 仅允许在平台管理端变更，且修改后只对新创建订单生效，不追溯历史订单与流水。
 *
 * @author Bulbasaur
 * @since 2026-12-14
 */
public enum StoreCommissionModeEnum {

    /** 按商品末级分类配置的佣金比例收取（默认方式，兼容存量店铺） */
    CATEGORY("按商品分类"),
    /** 按店铺统一配置的佣金比例收取（允许设为 0 表示免佣金） */
    STORE("按店铺比例");

    /** 中文业务说明 */
    private final String description;

    StoreCommissionModeEnum(String description) {
        this.description = description;
    }

    /**
     * 获取枚举的中文业务说明。
     *
     * @return 中文说明，如“按商品分类”或“按店铺比例”
     */
    public String description() {
        return description;
    }

    /**
     * 判断传入编码是否为合法的佣金收取方式。
     *
     * @param code 佣金收取方式编码
     * @return 是否为合法枚举值
     */
    public static boolean isValidCode(String code) {
        if (CharSequenceUtil.isBlank(code)) {
            return false;
        }
        for (StoreCommissionModeEnum value : values()) {
            if (value.name().equals(code)) {
                return true;
            }
        }
        return false;
    }

    /**
     * 按编码解析佣金收取方式；空值回退为 {@link #CATEGORY}，非法编码返回 null。
     *
     * @param code 佣金收取方式编码
     * @return 对应枚举值；非法非空编码时返回 null
     */
    public static StoreCommissionModeEnum resolveOrNull(String code) {
        if (CharSequenceUtil.isBlank(code)) {
            return CATEGORY;
        }
        for (StoreCommissionModeEnum value : values()) {
            if (value.name().equals(code)) {
                return value;
            }
        }
        return null;
    }

    /**
     * 将佣金来源编码转换为导出或展示用中文文案；无法识别或为空时返回空字符串。
     *
     * @param code 佣金来源编码
     * @return 中文说明或空字符串
     */
    public static String descriptionOf(String code) {
        if (CharSequenceUtil.isBlank(code)) {
            return "";
        }
        for (StoreCommissionModeEnum value : values()) {
            if (value.name().equals(code)) {
                return value.description;
            }
        }
        return "";
    }
}
