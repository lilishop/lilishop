package cn.lili.modules.member.entity.enums;

/**
 * 绉垎鍙戞斁/鍙樺姩鏉ユ簮鏋氫妇
 *
 * @author Bulbasaur
 * @since 2026/07/17
 */
public enum PointSourceEnum {

    REGISTER("鐢ㄦ埛娉ㄥ唽"),
    COMMENT("瀹㈡埛璇勪环"),
    ORDER("璁㈠崟鏀粯/涓嬪崟"),
    FULL_DISCOUNT("璁㈠崟婊′紭鎯?),
    BENEFIT("绛夌骇鏉冪泭"),
    SIGN("绛惧埌"),
    REFUND_BACK("閫€娆惧洖閫€"),
    ADMIN("鍚庡彴璋冩暣"),
    ORDER_PAY("璁㈠崟绉垎鎵ｅ噺"),
    /**
     * 绉垎鍏戝埜鎴愬姛鎵ｅ噺锛涘彂鍒稿け璐ユ暣浣撳洖婊氾紝鍒歌繃鏈熶笉杩旇繕銆?     */
    COUPON_EXCHANGE("绉垎鍏戝埜"),
    /**
     * 鍏嶈垂鎶藉绉垎濂栧姳锛涘彂濂栧拰璁板綍鍏卞悓鎻愪氦锛屽け璐ユ暣浣撳洖婊氥€?     */
    LOTTERY("鎶藉濂栧姳"),
    UNKNOWN("鏈煡");

    private final String description;

    PointSourceEnum(String description) {
        this.description = description;
    }

    /**
     * 鑾峰彇绉垎鏉ユ簮鐨勪笟鍔″悕绉般€?     *
     * @return 绉垎鏉ユ簮鍚嶇О
     */
    public String description() {
        return description;
    }
}
