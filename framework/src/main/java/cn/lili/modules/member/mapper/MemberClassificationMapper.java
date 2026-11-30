package cn.lili.modules.member.mapper;

import cn.hutool.core.util.IdUtil;
import cn.lili.modules.member.classification.ClassificationModels.PageResult;
import cn.lili.modules.member.classification.ClassificationRules;
import lombok.RequiredArgsConstructor;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.stereotype.Repository;

import java.math.BigInteger;
import java.sql.Timestamp;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * 客户分类参数化存取层；SQL 由内部服务构造，不接收客户端表名、字段或 SQL。
 * 新表使用明确业务字段，批量名单使用数据库分页及 INSERT SELECT，避免大 ID 列表。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@Repository
@RequiredArgsConstructor
public class MemberClassificationMapper {

    private static final DateTimeFormatter DATE_TIME_FORMATTER = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss");
    private static final long JS_MAX_SAFE_INTEGER = 9007199254740991L;
    private static final BigInteger JS_MAX_SAFE_BIGINT = BigInteger.valueOf(JS_MAX_SAFE_INTEGER);

    private final JdbcTemplate jdbc;

    /**
     * 生成业务记录雪花主键。
     *
     * @return 字符串形式的雪花 ID
     */
    public String id() {
        return IdUtil.getSnowflakeNextIdStr();
    }

    /**
     * 执行内部参数化查询，统一格式化时间字段并将 BIGINT 主键转为字符串，避免前端 JSON 精度丢失。
     *
     * @param sql  内部参数化 SQL
     * @param args 参数绑定值
     * @return 查询结果行集合
     */
    public List<Map<String, Object>> list(String sql, Object... args) {
        List<Map<String, Object>> rows = jdbc.queryForList(sql, args);
        for (Map<String, Object> row : rows) {
            row.replaceAll(MemberClassificationMapper::formatColumnValue);
        }
        return rows;
    }

    /**
     * 查询单条记录，无匹配时返回 null。
     *
     * @param sql  内部参数化 SQL
     * @param args 参数绑定值
     * @return 首行记录或 null
     */
    public Map<String, Object> one(String sql, Object... args) {
        List<Map<String, Object>> rows = list(sql, args);
        return rows.isEmpty() ? null : rows.getFirst();
    }

    /**
     * 查询聚合计数。
     *
     * @param sql  内部计数 SQL
     * @param args 参数绑定值
     * @return 计数结果
     */
    public long count(String sql, Object... args) {
        Long count = jdbc.queryForObject(sql, Long.class, args);
        return count == null ? 0 : count;
    }

    /**
     * 执行内部参数化写入，参与调用方事务。
     *
     * @param sql  内部写入 SQL
     * @param args 参数绑定值
     * @return 影响行数
     */
    public int update(String sql, Object... args) {
        return jdbc.update(sql, args);
    }

    /**
     * 同源 SQL 分页查询；页码与每页条数由服务端白名单边界限制。
     *
     * @param sql  无排序基础查询 SQL
     * @param args 参数绑定列表
     * @param page 页码（>= 1）
     * @param size 每页条数（1~100）
     * @return 分页结果
     */
    public PageResult page(String sql, List<Object> args, int page, int size) {
        ClassificationPageBounds.validate(page, size);
        long total = count("SELECT COUNT(*) FROM (" + sql + ") counted", args.toArray());
        List<Object> values = new ArrayList<>(args);
        values.add(size);
        values.add((page - 1L) * size);
        return new PageResult(list(sql + " ORDER BY id DESC LIMIT ? OFFSET ?", values.toArray()), total);
    }

    /**
     * 统一格式化 JDBC 返回的时间与雪花 ID 字段。
     *
     * @param column 列名
     * @param value  原始列值
     * @return 格式化后的列值
     */
    private static Object formatColumnValue(String column, Object value) {
        if (value instanceof LocalDateTime dt) {
            return dt.format(DATE_TIME_FORMATTER);
        }
        if (value instanceof Timestamp ts) {
            return ts.toLocalDateTime().format(DATE_TIME_FORMATTER);
        }
        if (value instanceof Long l && (isIdColumn(column) || Math.abs(l) > JS_MAX_SAFE_INTEGER)) {
            return l.toString();
        }
        if (value instanceof BigInteger bi && (isIdColumn(column) || bi.abs().compareTo(JS_MAX_SAFE_BIGINT) > 0)) {
            return bi.toString();
        }
        return value;
    }

    /**
     * 判断列名是否为主键或外键 ID 列。
     *
     * @param column 列名
     * @return 是否为 ID 列
     */
    private static boolean isIdColumn(String column) {
        if (column == null) {
            return false;
        }
        String lower = column.toLowerCase(Locale.ROOT);
        return lower.equals("id") || lower.endsWith("_id");
    }

    /**
     * 分页参数边界校验辅助类。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    private static final class ClassificationPageBounds {

        /**
         * 校验页码及分页大小，防止超大分页耗尽数据库资源。
         *
         * @param page 页码
         * @param size 每页条数
         */
        private static void validate(int page, int size) {
            ClassificationRules.require(page >= 1 && size >= 1 && size <= 100, "分页参数不合法");
        }
    }
}
