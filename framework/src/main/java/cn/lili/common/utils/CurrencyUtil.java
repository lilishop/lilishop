package cn.lili.common.utils;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.Arrays;
import java.util.Objects;

/**
 * 金额计算工具。
 * Decimal后缀入口全程使用十进制且不隐式舍入，除法及金额落位由调用方明确舍入规则。
 * 原有double入口保留历史舍入和除零行为，仅供尚未迁移的调用方使用。
 *
 * @author Bulbasaur
 * @since 2021/7/9 1:40 上午
 */
public final class CurrencyUtil {
    /**
     * 默认除法运算精度
     */
    private static final int DEF_DIV_SCALE = 2;

    /**
     * 这个类不能实例化
     */
    private CurrencyUtil() {
    }

    /**
     * 精确累加十进制金额，保留中间精度；空参数列表返回0，null不视为0。
     *
     * @param amounts 待累加金额，单位元，不得为null或包含null
     * @return 未舍入的合计，单位元
     */
    public static BigDecimal addDecimal(BigDecimal... amounts) {
        Objects.requireNonNull(amounts, "amounts");
        BigDecimal result = BigDecimal.ZERO;
        for (BigDecimal amount : amounts) {
            result = result.add(Objects.requireNonNull(amount, "amount"));
        }
        return result;
    }

    /**
     * 按顺序扣减十进制金额，保留中间精度；允许负结果，业务层负责判断可扣减额度。
     *
     * @param amount 被减金额，单位元，不得为null
     * @param deductions 扣减金额，单位元，不得为null或包含null
     * @return 未舍入的差额，单位元
     */
    public static BigDecimal subDecimal(BigDecimal amount, BigDecimal... deductions) {
        BigDecimal result = Objects.requireNonNull(amount, "amount");
        Objects.requireNonNull(deductions, "deductions");
        for (BigDecimal deduction : deductions) {
            result = result.subtract(Objects.requireNonNull(deduction, "deduction"));
        }
        return result;
    }

    /**
     * 金额乘数量或比例，不在中间步骤舍入；百分数须由调用方先转换为实际比例。
     *
     * @param amount 金额，单位元，不得为null
     * @param multiplier 数量或实际比例，不得为null
     * @return 未舍入的乘积，单位元
     */
    public static BigDecimal mulDecimal(BigDecimal amount, BigDecimal multiplier) {
        return Objects.requireNonNull(amount, "amount")
                .multiply(Objects.requireNonNull(multiplier, "multiplier"));
    }

    /**
     * 按调用方指定的精度与规则做十进制除法，除数为0时抛出异常，不掩盖计价错误。
     *
     * @param dividend 被除数，不得为null
     * @param divisor 除数，不得为null或0
     * @param scale 结果小数位数，不得为负；分摊比例应保留足够中间精度
     * @param roundingMode 舍入规则，不得为null
     * @return 指定精度的商，单位由被除数和除数共同确定
     * @throws ArithmeticException 除数为0或指定UNNECESSARY但需要舍入
     * @throws IllegalArgumentException 小数位数为负
     */
    public static BigDecimal divDecimal(BigDecimal dividend, BigDecimal divisor,
                                        int scale, RoundingMode roundingMode) {
        if (scale < 0) {
            throw new IllegalArgumentException("scale must not be negative");
        }
        return Objects.requireNonNull(dividend, "dividend").divide(
                Objects.requireNonNull(divisor, "divisor"), scale,
                Objects.requireNonNull(roundingMode, "roundingMode"));
    }

    /**
     * 在明确的业务落位点将元金额保留两位；不得用于每一步中间计算。
     *
     * @param amount 金额，单位元，不得为null；允许负数以支持改价和冲销
     * @param roundingMode 该业务规定的舍入规则，不得为null
     * @return 两位小数金额，单位元
     * @throws ArithmeticException 指定UNNECESSARY但需要舍入
     */
    public static BigDecimal scaleMoney(BigDecimal amount, RoundingMode roundingMode) {
        return Objects.requireNonNull(amount, "amount")
                .setScale(2, Objects.requireNonNull(roundingMode, "roundingMode"));
    }

    /**
     * 校验金额可精确表示为分并统一为两位小数，不对非法精度静默舍入。
     * 正负、上限、必填及归属限制仍由业务入口校验；历史null兼容须在读取边界明确处理。
     *
     * @param amount 金额，单位元，不得为null；多余的末尾0允许保留输入兼容性
     * @return 两位小数金额，单位元
     * @throws ArithmeticException 金额包含不足一分的非零部分
     */
    public static BigDecimal requireMoney(BigDecimal amount) {
        return scaleMoney(amount, RoundingMode.UNNECESSARY);
    }

    /**
     * 将元精确转换为long整数分，用于要求整数分的支付边界；不截断、不舍入、不允许溢出。
     * 渠道是否允许0、负数及渠道金额上限由调用方校验。
     *
     * @param amount 金额，单位元，不得为null
     * @return 整数金额，单位分
     * @throws ArithmeticException 存在不足一分的部分或超出long范围
     */
    public static long toFenExact(BigDecimal amount) {
        return Objects.requireNonNull(amount, "amount").movePointRight(2).longValueExact();
    }

    /**
     * 将整数分精确转换为元，不经过浮点数；允许负数以支持冲销记录。
     *
     * @param fen 金额，单位分
     * @return 两位小数金额，单位元
     */
    public static BigDecimal fromFen(long fen) {
        return BigDecimal.valueOf(fen, 2);
    }

    /**
     * 按既有金额累计口径逐项相加并HALF_UP保留两位，适用于已明确按分落位的业务步骤。
     * 中间精度需保留时使用addDecimal，不得以此方法替代所有中间运算；null不视为0。
     *
     * @param amounts 待累加金额，单位元，不得为null或包含null
     * @return 逐项落位的合计，单位元；空列表返回0
     */
    public static BigDecimal addMoney(BigDecimal... amounts) {
        Objects.requireNonNull(amounts, "amounts");
        BigDecimal result = BigDecimal.ZERO;
        for (BigDecimal amount : amounts) {
            result = scaleMoney(result.add(Objects.requireNonNull(amount, "amount")), RoundingMode.HALF_UP);
        }
        return result;
    }

    /**
     * 按既有金额扣减口径逐项相减后HALF_UP保留两位，允许负中间值以保留改价语义。
     *
     * @param amount 被减金额，单位元，不得为null
     * @param deductions 扣减金额，单位元，不得为null或包含null
     * @return 逐项落位的差额，单位元；无扣减项时保留原值
     */
    public static BigDecimal subMoney(BigDecimal amount, BigDecimal... deductions) {
        BigDecimal result = Objects.requireNonNull(amount, "amount");
        Objects.requireNonNull(deductions, "deductions");
        for (BigDecimal deduction : deductions) {
            result = scaleMoney(result.subtract(Objects.requireNonNull(deduction, "deduction")), RoundingMode.HALF_UP);
        }
        return result;
    }

    /**
     * 提供精确的加法运算。
     *
     * @return 累加之和
     */
    public static Double add(double... params) {
        BigDecimal result = new BigDecimal("0");
        for (double param : params) {
            BigDecimal bigParam = BigDecimal.valueOf(param);
            result = result.add(bigParam).setScale(2, RoundingMode.HALF_UP);
        }
        return result.doubleValue();
    }
    /**
     * 提供精确的减法运算。
     *
     * @return 第一个参数为被减数，其余数字为减数
     */
    public static Double sub(double... params) {
        BigDecimal result = BigDecimal.valueOf(params[0]);
        params = Arrays.stream(params).skip(1).toArray();
        for (double param : params) {
            BigDecimal bigParam = BigDecimal.valueOf(param);
            result = result.subtract(bigParam).setScale(2, RoundingMode.HALF_UP);
        }
        return result.doubleValue();
    }

    /**
     * 提供精确的乘法运算。
     *
     * @param v1 被乘数
     * @param v2 乘数
     * @return 两个参数的积
     */
    public static Double mul(double v1, double v2) {
        BigDecimal b1 = BigDecimal.valueOf(v1);
        BigDecimal b2 = BigDecimal.valueOf(v2);
        return b1.multiply(b2).setScale(2, RoundingMode.HALF_UP).doubleValue();
    }

    /**
     * 提供精确的乘法运算。
     *
     * @param v1    被乘数
     * @param v2    乘数
     * @param scale 表示表示需要精确到小数点以后几位。
     * @return 两个参数的积
     */
    public static Double mul(double v1, double v2, int scale) {
        if (scale < 0) {
            throw new IllegalArgumentException(
                    "The scale must be a positive integer or zero");
        }
        BigDecimal b1 = BigDecimal.valueOf(v1);
        BigDecimal b2 = BigDecimal.valueOf(v2);
        return b1.multiply(b2).setScale(scale, RoundingMode.HALF_UP).doubleValue();
    }

    /**
     * 历史浮点除法入口，结果保留两位并四舍五入，除数为0时返回0。
     *
     * @param v1 被除数
     * @param v2 除数
     * @return 两个参数的商
     */
    public static double div(double v1, double v2) {
        return div(v1, v2, DEF_DIV_SCALE);
    }

    /**
     * 提供（相对）精确的除法运算。 当发生除不尽的情况时，由scale参数指定精度，以后的数字四舍五入。
     *
     * @param v1    被除数
     * @param v2    除数
     * @param scale 表示表示需要精确到小数点以后几位。
     * @return 两个参数的商
     */
    public static double div(double v1, double v2, int scale) {
        if (scale < 0) {
            throw new IllegalArgumentException(
                    "The scale must be a positive integer or zero");
        }
        // 保留历史兼容：除数为0时返回0；新十进制入口会抛出异常。
        if (v2 == 0) {
            return 0;
        }
        BigDecimal b1 = BigDecimal.valueOf(v1);
        BigDecimal b2 = BigDecimal.valueOf(v2);
        return b1.divide(b2, scale, RoundingMode.HALF_UP).doubleValue();
    }

    /**
     * 金额转分
     *
     * @param money 金额
     * @return 转换单位为分
     */
    public static Integer fen(Double money) {
        double price = mul(money, 100);
        return (int) price;
    }

    /**
     * 历史浮点元转分入口，按HALF_UP取整；保留原有非精确long转换行为。
     * 新支付链路使用toFenExact，避免精度丢失及溢出。
     *
     * @param money 金额，单位元，不得为null
     * @return 整数金额，单位分
     */
    public static Long getFenLong(Double money) {
        BigDecimal bigDecimalValue = BigDecimal.valueOf(money);
        // 乘以 100 并四舍五入到最接近的整数
        BigDecimal fenValue = bigDecimalValue.multiply(BigDecimal.valueOf(100)).setScale(0, RoundingMode.HALF_UP);

        return fenValue.longValue();
    }

    /**
     * 金额转分
     *
     * @param money 金额
     * @return double类型分
     */
    public static double reversalFen(Integer money) {
        return div(money, 100);
    }
}
