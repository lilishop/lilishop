package cn.lili.modules.member.classification;

import org.junit.jupiter.api.Test;
import java.sql.Timestamp;
import java.time.LocalDate;
import java.time.LocalDateTime;
import static org.junit.jupiter.api.Assertions.*;

/**
 * 数据库驱动时间类型兼容测试，不读取数据源，避免每日指标因驱动差异失败。
 * @author Bulbasaur
 * @since 2026-11-27
 */
class ClassificationMetricTimeTest {
    /** 旧驱动Timestamp的日期边界保持不变。 */
    @Test void timestampBoundary(){assertEquals(LocalDate.of(2026,11,27),ClassificationMetricService.businessDay(Timestamp.valueOf("2026-11-27 00:00:00")));}
    /** 新驱动LocalDateTime无需强制转换为Timestamp。 */
    @Test void localDateTimeBoundary(){assertEquals(LocalDate.of(2026,11,27),ClassificationMetricService.businessDay(LocalDateTime.of(2026,11,27,0,0)));}
}
