package cn.lili.common.utils;

import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.math.RoundingMode;

import static org.junit.jupiter.api.Assertions.*;

/**
 * 金额工具的十进制精度、支付单位转换边界和旧接口兼容性测试。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
class CurrencyUtilTest {

    /**
     * 逐项金额落位与保留中间精度具有不同结果，兼容入口不能替代精确中间运算。
     */
    @Test
    void keepsExplicitLegacyMoneyRoundingSeparateFromExactArithmetic() {
        assertEquals(new BigDecimal("0.02"), CurrencyUtil.addMoney(new BigDecimal("0.005"), new BigDecimal("0.005")));
        assertEquals(new BigDecimal("0.010"), CurrencyUtil.addDecimal(new BigDecimal("0.005"), new BigDecimal("0.005")));
        assertEquals(new BigDecimal("0.01"), CurrencyUtil.subMoney(new BigDecimal("0.03"),
                new BigDecimal("0.006"), new BigDecimal("0.006")));
        assertEquals(new BigDecimal("0.018"), CurrencyUtil.subDecimal(new BigDecimal("0.03"),
                new BigDecimal("0.006"), new BigDecimal("0.006")));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.addMoney(BigDecimal.ONE, null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.subMoney(null, BigDecimal.ONE));
    }

    /**
     * 累加小于一分的中间值后再舍入，避免逐项舍入导致金额膨胀。
     */
    @Test
    void roundsOnlyAtExplicitMoneyBoundary() {
        BigDecimal total = CurrencyUtil.addDecimal(new BigDecimal("0.005"), new BigDecimal("0.005"));
        assertEquals(new BigDecimal("0.010"), total);
        assertEquals(new BigDecimal("0.01"), CurrencyUtil.scaleMoney(total, RoundingMode.HALF_UP));
        assertEquals(new BigDecimal("0.30"), CurrencyUtil.addDecimal(
                new BigDecimal("0.10"), new BigDecimal("0.20")));
        assertEquals(BigDecimal.ZERO, CurrencyUtil.addDecimal());
    }

    /**
     * 改价差额和多项优惠扣减保留符号及中间精度，不提前截断为分。
     */
    @Test
    void preservesSignedAdjustmentAndDiscountPrecision() {
        assertEquals(new BigDecimal("-0.005"), CurrencyUtil.subDecimal(
                new BigDecimal("0.01"), new BigDecimal("0.010"), new BigDecimal("0.005")));
        assertEquals(new BigDecimal("1.2345"), CurrencyUtil.subDecimal(new BigDecimal("1.2345")));
        assertEquals(new BigDecimal("-1.23"), CurrencyUtil.requireMoney(new BigDecimal("-1.2300")));
    }

    /**
     * 费率计算先保留小于一分的结果，再由结算规则选择舍入方式。
     */
    @Test
    void appliesExplicitRoundingToCommission() {
        BigDecimal commission = CurrencyUtil.mulDecimal(new BigDecimal("1.00"), new BigDecimal("0.015"));
        assertEquals(new BigDecimal("0.01500"), commission);
        assertEquals(new BigDecimal("0.02"), CurrencyUtil.scaleMoney(commission, RoundingMode.HALF_UP));
        assertEquals(new BigDecimal("0.01"), CurrencyUtil.scaleMoney(commission, RoundingMode.DOWN));
    }

    /**
     * 分摊比例允许高于金额小数位数的精度，并显式指定舍入。
     */
    @Test
    void dividesWithCallerSelectedIntermediatePrecision() {
        assertEquals(new BigDecimal("0.3333333333"), CurrencyUtil.divDecimal(
                BigDecimal.ONE, new BigDecimal("3"), 10, RoundingMode.HALF_UP));
        assertThrows(ArithmeticException.class, () -> CurrencyUtil.divDecimal(
                BigDecimal.ONE, new BigDecimal("3"), 2, RoundingMode.UNNECESSARY));
    }

    /**
     * 非法除数和精度不能伪装成正常的零金额。
     */
    @Test
    void rejectsZeroDivisorAndNegativeScale() {
        assertThrows(ArithmeticException.class, () -> CurrencyUtil.divDecimal(
                BigDecimal.ONE, BigDecimal.ZERO, 2, RoundingMode.HALF_UP));
        assertThrows(IllegalArgumentException.class, () -> CurrencyUtil.divDecimal(
                BigDecimal.ONE, BigDecimal.ONE, -1, RoundingMode.HALF_UP));
    }

    /**
     * 金额校验接受多余的末尾0，但拒绝不足一分的非零部分。
     */
    @Test
    void validatesPrecisionWithoutSilentlyRounding() {
        assertEquals(new BigDecimal("12.30"), CurrencyUtil.requireMoney(new BigDecimal("12.3000")));
        assertEquals(new BigDecimal("0.00"), CurrencyUtil.requireMoney(BigDecimal.ZERO));
        assertThrows(ArithmeticException.class, () -> CurrencyUtil.requireMoney(new BigDecimal("12.301")));
    }

    /**
     * 支付元分转换支持超过int的金额，往返转换不丢失一分。
     */
    @Test
    void convertsPaymentUnitsWithoutFloatingPointOrIntOverflow() {
        assertEquals(29L, CurrencyUtil.toFenExact(new BigDecimal("0.29")));
        assertEquals(2147483648L, CurrencyUtil.toFenExact(new BigDecimal("21474836.48")));
        assertEquals(new BigDecimal("21474836.48"), CurrencyUtil.fromFen(2147483648L));
        assertEquals(Long.MAX_VALUE, CurrencyUtil.toFenExact(CurrencyUtil.fromFen(Long.MAX_VALUE)));
        assertEquals(Long.MIN_VALUE, CurrencyUtil.toFenExact(CurrencyUtil.fromFen(Long.MIN_VALUE)));
        assertEquals(new BigDecimal("0.00"), CurrencyUtil.fromFen(0));
    }

    /**
     * 支付边界拒绝小数分和long溢出，不能截断或绕回另一金额。
     */
    @Test
    void rejectsFractionalFenAndLongOverflow() {
        assertThrows(ArithmeticException.class, () -> CurrencyUtil.toFenExact(new BigDecimal("0.001")));
        assertThrows(ArithmeticException.class, () -> CurrencyUtil.toFenExact(new BigDecimal("-0.001")));
        assertThrows(ArithmeticException.class, () -> CurrencyUtil.toFenExact(new BigDecimal("92233720368547758.08")));
        assertThrows(ArithmeticException.class, () -> CurrencyUtil.toFenExact(new BigDecimal("-92233720368547758.09")));
    }

    /**
     * 新入口不把缺失金额自动补0，避免掩盖必填数据缺失。
     */
    @Test
    void rejectsMissingAmountsAndRoundingRules() {
        assertThrows(NullPointerException.class, () -> CurrencyUtil.addDecimal((BigDecimal[]) null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.addDecimal(BigDecimal.ONE, null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.subDecimal(null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.subDecimal(BigDecimal.ONE, (BigDecimal[]) null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.subDecimal(BigDecimal.ONE, (BigDecimal) null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.mulDecimal(null, BigDecimal.ONE));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.mulDecimal(BigDecimal.ONE, null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.divDecimal(null, BigDecimal.ONE, 2, RoundingMode.DOWN));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.divDecimal(BigDecimal.ONE, null, 2, RoundingMode.DOWN));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.divDecimal(BigDecimal.ONE, BigDecimal.ONE, 2, null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.requireMoney(null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.scaleMoney(BigDecimal.ONE, null));
        assertThrows(NullPointerException.class, () -> CurrencyUtil.toFenExact(null));
    }

    /**
     * 新入口上线期间旧调用方继续使用原有的中间舍入、除零及元分转换口径。
     */
    @Test
    void preservesLegacyEntryPointBehaviorDuringMigration() {
        assertEquals(0.02d, CurrencyUtil.add(0.005d, 0.005d).doubleValue());
        assertEquals(0d, CurrencyUtil.div(1d, 0d));
        assertEquals(1L, CurrencyUtil.getFenLong(0.005d).longValue());
        assertEquals(29, CurrencyUtil.fen(0.29d).intValue());
    }
}
