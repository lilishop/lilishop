package cn.lili.modules.statistics.entity.vo;

import cn.lili.common.utils.CurrencyUtil;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.math.BigDecimal;
import java.math.RoundingMode;

/**
 * 带环比的统计指标
 *
 * @author Bulbasaur
 * @since 2026/07/17
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class OverViewMetricVO {

    @Schema(description = "当前周期数值")
    private BigDecimal current;

    @Schema(description = "上一周期数值")
    private BigDecimal lastPeriod;

    @Schema(description = "环比百分比字符串，如 +50%、-33%")
    private String rate;

    @Schema(description = "涨跌方向：UP/DOWN/FLAT")
    private String trend;

    /**
     * 根据本期、上期十进制数值构建环比指标。
     * 公式：(本期-上期)/上期*100%；上期为0时本期&gt;0记+100%，本期=0记0%。
     *
     * @param current    当前周期数值
     * @param lastPeriod 上一周期数值
     * @return 环比统计指标对象
     */
    public static OverViewMetricVO of(BigDecimal current, BigDecimal lastPeriod) {
        BigDecimal cur = current == null ? BigDecimal.ZERO : current;
        BigDecimal last = lastPeriod == null ? BigDecimal.ZERO : lastPeriod;
        OverViewMetricVO vo = new OverViewMetricVO();
        vo.setCurrent(cur);
        vo.setLastPeriod(last);

        BigDecimal diff = CurrencyUtil.subDecimal(cur, last);
        String rate;
        String trend;
        if (last.compareTo(BigDecimal.ZERO) == 0) {
            if (cur.compareTo(BigDecimal.ZERO) == 0) {
                rate = "0%";
                trend = "FLAT";
            } else {
                rate = "+100%";
                trend = "UP";
            }
        } else {
            BigDecimal percent = CurrencyUtil.divDecimal(
                    CurrencyUtil.mulDecimal(diff, BigDecimal.valueOf(100)),
                    last, 0, RoundingMode.HALF_UP);
            long rounded = percent.longValue();
            if (rounded > 0) {
                rate = "+" + rounded + "%";
                trend = "UP";
            } else if (rounded < 0) {
                rate = rounded + "%";
                trend = "DOWN";
            } else {
                rate = "0%";
                trend = "FLAT";
            }
        }
        vo.setRate(rate);
        vo.setTrend(trend);
        return vo;
    }

    /**
     * 兼容浮点参数的环比指标构造方法。
     *
     * @param current    当前周期数值
     * @param lastPeriod 上一周期数值
     * @return 环比统计指标对象
     */
    public static OverViewMetricVO of(Double current, Double lastPeriod) {
        return of(current == null ? BigDecimal.ZERO : BigDecimal.valueOf(current),
                lastPeriod == null ? BigDecimal.ZERO : BigDecimal.valueOf(lastPeriod));
    }

    /**
     * 兼容长整型计数参数的环比指标构造方法。
     *
     * @param current    当前周期数值
     * @param lastPeriod 上一周期数值
     * @return 环比统计指标对象
     */
    public static OverViewMetricVO of(Long current, Long lastPeriod) {
        return of(current == null ? BigDecimal.ZERO : BigDecimal.valueOf(current),
                lastPeriod == null ? BigDecimal.ZERO : BigDecimal.valueOf(lastPeriod));
    }
}
