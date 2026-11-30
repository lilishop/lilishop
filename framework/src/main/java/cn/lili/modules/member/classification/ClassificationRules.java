package cn.lili.modules.member.classification;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import org.springframework.stereotype.Component;

import java.math.BigDecimal;
import java.sql.Timestamp;
import java.time.LocalDate;
import java.time.ZoneId;
import java.time.format.DateTimeParseException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;

import static cn.lili.modules.member.classification.ClassificationModels.Condition;
import static cn.lili.modules.member.classification.ClassificationModels.Predicate;
import static cn.lili.modules.member.classification.ClassificationModels.Rule;

/**
 * 客户分类公共条件编译器，所有条件均参数化，默认门禁不受 OR 条件影响。
 * 属性按采集时查询，交易指标使用指定批次；相对日期统一按上海业务日计算。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@Component
public class ClassificationRules {

    public static final ZoneId ZONE = ZoneId.of("Asia/Shanghai");
    public static final String ELIGIBLE = "m.delete_flag=0 AND m.disabled=1";
    private static final BigDecimal MAX_NUMBER_BOUND = new BigDecimal("9999999999999999.99");

    /**
     * 校验业务条件，不将参数异常暴露为 SQL 错误。
     *
     * @param condition 业务条件
     * @param message   失败提示
     */
    public static void require(boolean condition, String message) {
        if (!condition) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, message);
        }
    }

    /**
     * 校验并去重 ID 列表，禁止空集合与超大客户端列表。
     *
     * @param ids 主键集合
     * @return 有序去重 ID 列表
     */
    public static List<String> ids(List<String> ids) {
        require(ids != null && !ids.isEmpty() && ids.size() <= 1000, "请选择1至1000个对象");
        require(ids.stream().allMatch(v -> v != null && v.matches("[A-Za-z0-9_-]{1,64}")), "对象ID不合法");
        return new ArrayList<>(new LinkedHashSet<>(ids));
    }

    /**
     * 编译全部（AND）或任一（OR）平铺条件；无消费记录必须显式使用 NEVER。
     *
     * @param rule  平铺规则
     * @param batch 指标批次 ID（使用交易条件时必填）
     * @param day   计算业务日（上海时区）
     * @return 参数化 SQL 条件
     */
    public Predicate compile(Rule rule, String batch, LocalDate day) {
        require(rule != null && Set.of("AND", "OR").contains(rule.match()), "请选择全部或任一条件");
        require(rule.conditions() != null && !rule.conditions().isEmpty() && rule.conditions().size() <= 20, "请设置1至20项条件");
        List<String> clauses = new ArrayList<>();
        List<Object> args = new ArrayList<>();
        for (Condition condition : rule.conditions()) {
            require(condition != null && condition.field() != null && condition.operator() != null, "条件不完整");
            Predicate compiled = compileCondition(condition, batch, day);
            clauses.add("(" + compiled.sql() + ")");
            args.addAll(compiled.args());
        }
        String joined = String.join(" " + rule.match() + " ", clauses);
        return new Predicate(ELIGIBLE + " AND (" + joined + ")", args);
    }

    /**
     * 单条件白名单编译；数值及日期均先解析校验后绑定参数。
     *
     * @param condition 单项条件
     * @param batch     交易指标批次 ID
     * @param day       当前上海业务日
     * @return 参数化条件片段
     */
    private Predicate compileCondition(Condition condition, String batch, LocalDate day) {
        String field = condition.field();
        String operator = condition.operator();
        List<String> values = condition.values() == null ? List.of() : condition.values();
        require(values.stream().allMatch(v -> v != null && v.length() <= 128), "条件值为空或过长");

        if (Set.of("GROUP", "TAG", "GRADE").contains(field)) {
            return compileTaxonomyCondition(field, operator, values);
        }
        if ("POINT".equals(field)) {
            return compileRange("m.point", condition, false);
        }
        if ("BIRTHDAY".equals(field)) {
            require(Set.of("MONTH", "CURRENT").contains(operator), "生日仅支持月份");
            int month = "CURRENT".equals(operator) ? day.getMonthValue() : parseInt(single(values), 1, 12);
            return new Predicate("MONTH(m.birthday)=?", List.of(month));
        }
        if (Set.of("REGISTER", "LOGIN").contains(field)) {
            String column = "REGISTER".equals(field) ? "m.create_time" : "m.last_login_date";
            return compileDate(column, condition, day);
        }
        return compileMetricCondition(condition, field, operator, batch, day);
    }

    /**
     * 编译分组、标签、客户等级三类分类条件。
     *
     * @param field    字段编码（GROUP / TAG / GRADE）
     * @param operator 操作符（IN / NOT_IN / ALL）
     * @param values   目标 ID 列表
     * @return 参数化条件片段
     */
    private Predicate compileTaxonomyCondition(String field, String operator, List<String> values) {
        List<String> targetIds = ids(values);
        require(Set.of("IN", "NOT_IN", "ALL").contains(operator) && (!"GRADE".equals(field) || !"ALL".equals(operator)),
                "分类条件操作不支持");
        if ("GRADE".equals(field)) {
            String sql = "NOT_IN".equals(operator)
                    ? "(m.grade_id IS NULL OR m.grade_id NOT IN (" + marks(targetIds.size()) + "))"
                    : "m.grade_id IN (" + marks(targetIds.size()) + ")";
            return new Predicate(sql, new ArrayList<>(targetIds));
        }
        String table = "GROUP".equals(field) ? "li_member_group_user" : "li_member_tag_relation";
        String column = "GROUP".equals(field) ? "group_id" : "tag_id";
        String base = "SELECT 1 FROM " + table + " r WHERE r.member_id=m.id AND r.delete_flag=0 AND r." + column;
        if ("ALL".equals(operator)) {
            String sql = targetIds.stream()
                    .map(v -> "EXISTS (" + base + "=?)")
                    .reduce((a, b) -> a + " AND " + b)
                    .orElseThrow();
            return new Predicate(sql, new ArrayList<>(targetIds));
        }
        String prefix = "NOT_IN".equals(operator) ? "NOT " : "";
        return new Predicate(prefix + "EXISTS (" + base + " IN (" + marks(targetIds.size()) + "))", new ArrayList<>(targetIds));
    }

    /**
     * 编译交易指标条件（有效购买次数、净成交金额、最近有效购买）。
     *
     * @param condition 单项条件
     * @param field     字段编码（COUNT / AMOUNT / PURCHASE）
     * @param operator  操作符
     * @param batch     当前成功指标批次 ID
     * @param day       当前上海业务日
     * @return 参数化条件片段
     */
    private Predicate compileMetricCondition(Condition condition, String field, String operator, String batch, LocalDate day) {
        require(Set.of("COUNT", "AMOUNT", "PURCHASE").contains(field), "未知圈选字段");
        require(batch != null, "交易指标尚未初始化，请等待指标任务成功");
        int period = condition.period() == null ? 0 : condition.period();
        require(Set.of(0, 30, 90, 365).contains(period), "统计周期不支持");
        String metricPrefix = "SELECT 1 FROM li_member_metric t WHERE t.member_id=m.id AND t.batch_id=? AND t.period_days=? AND ";
        if ("PURCHASE".equals(field)) {
            require(period == 0, "最近购买使用累计口径");
            if ("NEVER".equals(operator)) {
                return new Predicate("NOT EXISTS (" + metricPrefix + "t.purchase_count>0)", List.of(batch, period));
            }
            Predicate datePredicate = compileDate("t.last_purchase_time", condition, day);
            return new Predicate("EXISTS (" + metricPrefix + datePredicate.sql() + ")", concat(List.of(batch, period), datePredicate.args()));
        }
        String metricColumn = "COUNT".equals(field) ? "t.purchase_count" : "t.net_amount";
        String expr = "COALESCE((SELECT " + metricColumn + " FROM li_member_metric t WHERE t.member_id=m.id AND t.batch_id=? AND t.period_days=?),0)";
        Predicate rangePredicate = compileRange(expr, condition, "AMOUNT".equals(field));
        return new Predicate(rangePredicate.sql(), concat(List.of(batch, period), rangePredicate.args()));
    }

    /**
     * 解析闭合数值区间，金额最多两位小数、次数与积分为非负整数。
     *
     * @param column    目标列或表达式
     * @param condition 数值条件
     * @param money     是否为金额字段（允许两位小数）
     * @return 参数化区间条件
     */
    private Predicate compileRange(String column, Condition condition, boolean money) {
        require("BETWEEN".equals(condition.operator()) && condition.values() != null && condition.values().size() == 2,
                "请输入完整上下限");
        try {
            BigDecimal lo = new BigDecimal(condition.values().get(0));
            BigDecimal hi = new BigDecimal(condition.values().get(1));
            int maxScale = money ? 2 : 0;
            require(lo.signum() >= 0 && hi.compareTo(lo) >= 0 && hi.compareTo(MAX_NUMBER_BOUND) <= 0
                    && lo.scale() <= maxScale && hi.scale() <= maxScale, "数值范围或精度不正确");
            return new Predicate(column + " BETWEEN ? AND ?", List.of(lo, hi));
        } catch (NumberFormatException e) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "数值不合法");
        }
    }

    /**
     * 编译日期范围（左闭右开）；超过 N 天不包含从未发生的记录。
     *
     * @param column    日期列名
     * @param condition 日期条件
     * @param day       当前上海业务日
     * @return 参数化日期条件
     */
    private Predicate compileDate(String column, Condition condition, LocalDate day) {
        List<String> values = condition.values() == null ? List.of() : condition.values();
        String operator = condition.operator();
        if ("NEVER".equals(operator)) {
            return new Predicate(column + " IS NULL", List.of());
        }
        if ("RECENT".equals(operator) || "BEFORE".equals(operator)) {
            int days = parseInt(single(values), 1, 3650);
            Timestamp start = Timestamp.valueOf(day.minusDays(days).atStartOfDay());
            if ("BEFORE".equals(operator)) {
                return new Predicate(column + " IS NOT NULL AND " + column + "<?", List.of(start));
            }
            return new Predicate(column + ">=? AND " + column + "<?", List.of(start, Timestamp.valueOf(day.atStartOfDay())));
        }
        require("BETWEEN".equals(operator) && values.size() == 2, "日期条件不支持");
        try {
            LocalDate lo = LocalDate.parse(values.get(0));
            LocalDate hi = LocalDate.parse(values.get(1));
            require(!hi.isBefore(lo), "日期范围不正确");
            return new Predicate(
                    column + ">=? AND " + column + "<?",
                    List.of(Timestamp.valueOf(lo.atStartOfDay()), Timestamp.valueOf(hi.plusDays(1).atStartOfDay())));
        } catch (DateTimeParseException e) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "日期格式应为yyyy-MM-dd");
        }
    }

    /**
     * 解析并限制整数边界。
     *
     * @param value 字符串数值
     * @param lo    允许最小值
     * @param hi    允许最大值
     * @return 解析后的整数
     */
    private int parseInt(String value, int lo, int hi) {
        try {
            int parsed = Integer.parseInt(value);
            require(parsed >= lo && parsed <= hi, "整数超出允许范围");
            return parsed;
        } catch (NumberFormatException e) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "请输入整数");
        }
    }

    /**
     * 读取唯一条件值。
     *
     * @param values 条件值列表
     * @return 唯一值
     */
    private String single(List<String> values) {
        require(values.size() == 1, "条件值数量不正确");
        return values.getFirst();
    }

    /**
     * 生成固定数量的 JDBC 参数占位符。
     *
     * @param count 参数数量
     * @return 逗号分隔的问号占位符
     */
    public static String marks(int count) {
        return String.join(",", Collections.nCopies(count, "?"));
    }

    /**
     * 合并两个参数列表，不拼接任何业务值到 SQL。
     *
     * @param first  前段参数
     * @param second 后段参数
     * @return 合并后的参数列表
     */
    private List<Object> concat(List<?> first, List<?> second) {
        List<Object> merged = new ArrayList<>(first);
        merged.addAll(second);
        return merged;
    }
}
