package cn.lili.modules.member.classification;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.member.entity.vo.MemberSearchVO;
import org.junit.jupiter.api.Test;

import java.math.BigDecimal;
import java.time.LocalDate;
import java.util.List;

import static cn.lili.modules.member.classification.ClassificationModels.Condition;
import static cn.lili.modules.member.classification.ClassificationModels.Predicate;
import static cn.lili.modules.member.classification.ClassificationModels.Rule;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * 客户圈选的默认门禁、空名单、SQL 注入、日期边界及金额范围回归测试，不连接数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
class ClassificationRulesTest {

    private final ClassificationRules rules = new ClassificationRules();
    private final LocalDate day = LocalDate.of(2026, 11, 27);

    /** 构建单项业务规则。 */
    private Predicate compile(String field, String op, List<String> values, Integer period) {
        return rules.compile(new Rule("AND", List.of(new Condition(field, op, values, period))), "batch-1", day);
    }

    /** OR 组合不能绕过注销和禁用门禁。 */
    @Test
    void orAlwaysPreservesEligibility() {
        Predicate predicate = rules.compile(new Rule("OR", List.of(
                new Condition("POINT", "BETWEEN", List.of("0", "10"), 0),
                new Condition("BIRTHDAY", "CURRENT", List.of(), 0))), null, day);
        assertTrue(predicate.sql().startsWith("m.delete_flag=0 AND m.disabled=1 AND ("));
        assertTrue(predicate.sql().contains(" OR "));
    }

    /** 空名单不能变成全体客户。 */
    @Test
    void emptyIdsAreRejected() {
        assertThrows(ServiceException.class, () -> ClassificationRules.ids(List.of()));
    }

    /** ID 中的 SQL 控制字符不能进入查询。 */
    @Test
    void maliciousIdsAreRejected() {
        assertThrows(ServiceException.class, () -> compile("TAG", "IN", List.of("x') OR 1=1 --"), 0));
    }

    /** 未知字段必须失败，不能忽略并扩大范围。 */
    @Test
    void unknownFieldIsRejected() {
        assertThrows(ServiceException.class, () -> compile("m.password", "BETWEEN", List.of("0", "1"), 0));
    }

    /** 多标签全部匹配需要每个标签各自存在。 */
    @Test
    void allTagsUsesSeparateRelations() {
        Predicate predicate = compile("TAG", "ALL", List.of("tag-1", "tag-2"), 0);
        assertEquals(List.of("tag-1", "tag-2"), predicate.args());
        assertEquals(2, predicate.sql().split("EXISTS", -1).length - 1);
    }

    /** 最近 N 天以上海业务日零点为右开边界。 */
    @Test
    void recentDateUsesHalfOpenWindow() {
        Predicate predicate = compile("REGISTER", "RECENT", List.of("7"), 0);
        assertEquals("2026-11-20 00:00:00.0", predicate.args().get(0).toString());
        assertEquals("2026-11-27 00:00:00.0", predicate.args().get(1).toString());
    }

    /** 沉睡客户条件不能错误包含从未购买客户。 */
    @Test
    void dormantRequiresAnActualPurchase() {
        Predicate predicate = compile("PURCHASE", "BEFORE", List.of("60"), 0);
        assertTrue(predicate.sql().contains("EXISTS"));
        assertTrue(predicate.sql().contains("last_purchase_time IS NOT NULL"));
    }

    /** 从未购买用无有效交易匹配，不以日期默认值代替。 */
    @Test
    void neverPurchasedUsesAbsentMetric() {
        assertTrue(compile("PURCHASE", "NEVER", List.of(), 0).sql().contains("NOT EXISTS"));
    }

    /** 交易指标未初始化时拒绝交易条件，基础条件仍能使用。 */
    @Test
    void metricsMustBeInitialized() {
        assertThrows(ServiceException.class,
                () -> rules.compile(new Rule("AND", List.of(new Condition("COUNT", "BETWEEN", List.of("0", "0"), 0))), null, day));
        assertDoesNotThrow(
                () -> rules.compile(new Rule("AND", List.of(new Condition("BIRTHDAY", "CURRENT", List.of(), 0))), null, day));
    }

    /** 金额精度不得超过两位小数。 */
    @Test
    void moneyPrecisionIsValidated() {
        assertThrows(ServiceException.class, () -> compile("AMOUNT", "BETWEEN", List.of("0", "1.001"), 0));
    }

    /** 指数形式也不能绕过金额上限。 */
    @Test
    void hugeExponentIsRejected() {
        assertThrows(ServiceException.class, () -> compile("AMOUNT", "BETWEEN", List.of("0", "1e9999"), 0));
    }

    /** 上下限反转必须失败。 */
    @Test
    void invertedRangeIsRejected() {
        assertThrows(ServiceException.class, () -> compile("POINT", "BETWEEN", List.of("100", "1"), 0));
    }

    /** 金额绑定保留十进制，未支付或无交易按零净额匹配。 */
    @Test
    void moneyUsesBoundDecimal() {
        Predicate predicate = compile("AMOUNT", "BETWEEN", List.of("0.01", "12.34"), 30);
        assertEquals(new BigDecimal("12.34"), predicate.args().getLast());
        assertFalse(predicate.sql().contains("12.34"));
    }

    /** 未定级客户满足不属于指定等级条件。 */
    @Test
    void absentGradeMatchesNotIn() {
        assertTrue(compile("GRADE", "NOT_IN", List.of("gold"), 0).sql().contains("IS NULL"));
    }

    /** 禁止不支持的统计周期。 */
    @Test
    void unsupportedPeriodIsRejected() {
        assertThrows(ServiceException.class, () -> compile("COUNT", "BETWEEN", List.of("0", "1"), 7));
    }

    /** 空规则不能在误操作时圈选全体。 */
    @Test
    void emptyRuleIsRejected() {
        assertThrows(ServiceException.class, () -> rules.compile(new Rule("AND", List.of()), null, day));
    }

    /** 全部筛选结果不能遗漏原客户列表的分组、标签及手机号。 */
    @Test
    void basicFiltersKeepAllRestrictions() {
        MemberSearchVO filter = new MemberSearchVO();
        filter.setGroupId("buyers");
        filter.setTagId("clothing");
        filter.setMobile("138");
        Predicate predicate = ClassificationMemberFilters.compile(filter);
        assertTrue(predicate.sql().contains("gu.group_id=?"));
        assertTrue(predicate.sql().contains("tr.tag_id=?"));
        assertEquals(List.of("%138%", "buyers", "clothing"), predicate.args());
    }

    /** 非法状态不能被解释成禁用并改变运营范围。 */
    @Test
    void invalidBasicStatusIsRejected() {
        MemberSearchVO filter = new MemberSearchVO();
        filter.setDisabled("ALL_OR_1=1");
        assertThrows(ServiceException.class, () -> ClassificationMemberFilters.compile(filter));
    }
}
