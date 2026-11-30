package cn.lili.modules.member.classification;

import cn.lili.modules.member.mapper.MemberClassificationMapper;
import com.alibaba.fastjson2.JSON;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.support.TransactionTemplate;

import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static cn.lili.modules.member.classification.ClassificationModels.Condition;
import static cn.lili.modules.member.classification.ClassificationModels.PageResult;
import static cn.lili.modules.member.classification.ClassificationModels.Predicate;
import static cn.lili.modules.member.classification.ClassificationModels.Rule;
import static cn.lili.modules.member.classification.ClassificationModels.Segment;
import static cn.lili.modules.member.classification.ClassificationModels.Source;
import static cn.lili.modules.member.classification.ClassificationModels.Status;
import static cn.lili.modules.member.classification.ClassificationRules.ELIGIBLE;
import static cn.lili.modules.member.classification.ClassificationRules.ZONE;
import static cn.lili.modules.member.classification.ClassificationRules.ids;
import static cn.lili.modules.member.classification.ClassificationRules.marks;
import static cn.lili.modules.member.classification.ClassificationRules.require;

/**
 * 分组、标签、筛选和分群共用的名单快照与分群管理服务；名单成员固定，运营期间不重新圈人。
 * 分群计算失败保留上一成功版本，发布时比较规则版本，禁止旧任务覆盖新规则。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@Service
@RequiredArgsConstructor
public class ClassificationAudienceService {

    private static final String MEMBERS_SELECT =
            "SELECT m.id, m.nick_name, CONCAT(LEFT(m.mobile,3),'****',RIGHT(m.mobile,4)) mobile, m.point, m.grade_id FROM li_member m";
    private static final DateTimeFormatter DISPLAY_TIME = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss");

    private final MemberClassificationMapper db;
    private final ClassificationRules rules;
    private final ClassificationTaxonomyService taxonomy;
    private final TransactionTemplate tx;

    /**
     * 获取最新成功发布的交易指标批次 ID；尚未初始化时返回 null，允许非交易条件正常运行。
     *
     * @return 最新成功批次 ID 或 null
     */
    public String batch() {
        Map<String, Object> row = db.one(
                "SELECT id FROM li_member_metric_batch WHERE status=? ORDER BY create_time DESC, id DESC LIMIT 1",
                Status.SUCCESS);
        return row == null ? null : row.get("id").toString();
    }

    /**
     * 编译统一名单来源为参数化 SQL 谓词；分群来源仅允许使用当前规则版本且 48 小时内的成功结果。
     *
     * @param source 客户来源定义
     * @param batch  当前有效交易指标批次 ID（可为 null）
     * @return 参数化 SQL 条件片段
     */
    public Predicate source(Source source, String batch) {
        require(source != null && source.type() != null, "请选择客户来源");
        if ("FILTER".equals(source.type())) {
            taxonomy.validateRule(source.rule());
            Predicate advanced = rules.compile(source.rule(), batch, LocalDate.now(ZONE));
            if (source.filter() == null) {
                return advanced;
            }
            Predicate basic = ClassificationMemberFilters.compile(source.filter());
            List<Object> args = new ArrayList<>(advanced.args());
            args.addAll(basic.args());
            return new Predicate("(" + advanced.sql() + ") AND (" + basic.sql() + ")", args);
        }
        List<String> targetIds = ids(source.ids());
        if ("IDS".equals(source.type())) {
            return new Predicate(ELIGIBLE + " AND m.id IN (" + marks(targetIds.size()) + ")", new ArrayList<>(targetIds));
        }
        if ("GROUP".equals(source.type()) || "TAG".equals(source.type())) {
            Rule rule = new Rule("AND", List.of(new Condition(source.type(), "IN", targetIds, 0)));
            taxonomy.validateRule(rule);
            return rules.compile(rule, batch, LocalDate.now(ZONE));
        }
        require("SEGMENT".equals(source.type()) && targetIds.size() == 1, "来源类型不支持");
        Map<String, Object> segment = db.one(
                "SELECT * FROM li_member_segment WHERE id=? AND delete_flag=0",
                targetIds.getFirst());
        require(segment != null && truth(segment.get("enabled")), "分群不存在或已暂停");
        taxonomy.validateRule(JSON.parseObject(segment.get("rule_json").toString(), Rule.class));
        Map<String, Object> snapshot = segment.get("snapshot_id") == null ? null : db.one(
                "SELECT * FROM li_member_audience_snapshot WHERE id=? AND status=? AND rule_version=? "
                        + "AND create_time>=DATE_SUB(NOW(), INTERVAL 48 HOUR)",
                segment.get("snapshot_id"), Status.SUCCESS, segment.get("rule_version"));
        require(snapshot != null, "分群结果未更新或超过48小时，请先刷新");
        return new Predicate(
                ELIGIBLE + " AND EXISTS (SELECT 1 FROM li_member_audience_member a WHERE a.snapshot_id=? AND a.member_id=m.id)",
                List.of(snapshot.get("id")));
    }

    /**
     * 预览指定来源的命中人数与脱敏客户样例，并附带指标截止与属性采集时间元数据。
     *
     * @param source 客户来源定义
     * @param page   页码
     * @param size   每页条数
     * @return 分页样例及数据时间元数据
     */
    public PageResult preview(Source source, int page, int size) {
        String batchId = batch();
        Predicate predicate = source(source, batchId);
        Map<String, Object> metadata = new LinkedHashMap<>();
        metadata.put("batchId", Objects.toString(batchId, ""));
        Map<String, Object> metric = batchId == null ? null
                : db.one("SELECT payment_cutoff FROM li_member_metric_batch WHERE id=?", batchId);
        metadata.put("paymentCutoff", metric == null ? "未初始化" : metric.get("payment_cutoff").toString());
        metadata.put("attributesCollectedAt", LocalDateTime.now(ZONE).format(DISPLAY_TIME));
        PageResult result = db.page(MEMBERS_SELECT + " WHERE " + predicate.sql(), predicate.args(), page, size);
        return new PageResult(result.records(), result.total(), metadata);
    }

    /**
     * 提交异步固定名单快照请求；分群来源直接复用当前已发布的有效快照 ID。
     *
     * @param source 客户来源定义
     * @param actor  操作管理员 ID
     * @return 名单快照 ID
     */
    public String snapshot(Source source, String actor) {
        Predicate predicate = source(source, batch());
        if ("SEGMENT".equals(source.type())) {
            return predicate.args().getFirst().toString();
        }
        String id = db.id();
        db.update(
                "INSERT INTO li_member_audience_snapshot(id, source_json, created_by, status) VALUES (?,?,?,?)",
                id, JSON.toJSONString(source), actor, Status.PENDING);
        return id;
    }

    /**
     * 查询快照状态概要及关联的交易指标截止时间。
     *
     * @param id 快照主键 ID
     * @return 快照概要记录
     */
    public Map<String, Object> snapshotInfo(String id) {
        Map<String, Object> row = db.one(
                "SELECT a.*, b.payment_cutoff FROM li_member_audience_snapshot a "
                        + "LEFT JOIN li_member_metric_batch b ON b.id=a.batch_id WHERE a.id=?",
                id);
        require(row != null, "名单不存在");
        return row;
    }

    /**
     * 分页查看已冻结名单中的客户基础资料；成员资格固定，不重新圈选。
     *
     * @param id   快照主键 ID
     * @param page 页码
     * @param size 每页条数
     * @return 客户分页列表
     */
    public PageResult members(String id, int page, int size) {
        snapshotInfo(id);
        return db.page(
                MEMBERS_SELECT + " JOIN li_member_audience_member a ON a.member_id=m.id WHERE a.snapshot_id=? AND m.delete_flag=0",
                List.of(id), page, size);
    }

    /**
     * 新增或更新客户分群；编辑时递增 rule_version，启用状态会自动排队一次异步计算。
     *
     * @param dto   分群维护参数
     * @param actor 操作管理员 ID
     * @return 分群主键 ID
     */
    public String save(Segment dto, String actor) {
        return tx.execute(status -> {
            String name = ClassificationTaxonomyService.name(dto.name());
            boolean enabled = !Boolean.FALSE.equals(dto.enabled());
            if (enabled) {
                taxonomy.validateRule(dto.rule());
            }
            rules.compile(dto.rule(), batch(), LocalDate.now(ZONE));
            String id = dto.id() == null ? db.id() : dto.id();
            require(db.count("SELECT COUNT(*) FROM li_member_segment WHERE name=? AND delete_flag=0 AND id<>?", name, id) == 0,
                    "分群名称已存在");
            if (dto.id() == null) {
                db.update(
                        "INSERT INTO li_member_segment(id, name, rule_json, enabled, created_by) VALUES (?,?,?,?,?)",
                        id, name, JSON.toJSONString(dto.rule()), enabled, actor);
            } else {
                require(db.one("SELECT id FROM li_member_segment WHERE id=? AND delete_flag=0 FOR UPDATE", id) != null,
                        "分群不存在");
                db.update(
                        "UPDATE li_member_segment SET name=?, rule_json=?, enabled=?, rule_version=rule_version+1, update_time=NOW() WHERE id=?",
                        name, JSON.toJSONString(dto.rule()), enabled, id);
            }
            if (enabled) {
                refresh(id, actor);
            }
            return id;
        });
    }

    /**
     * 为指定启用分群排队一次异步重算；同一规则版本已有待执行或计算中任务时直接复用，不重复排队。
     *
     * @param id    分群主键 ID
     * @param actor 触发者（管理员 ID 或 SYSTEM）
     * @return 快照 ID
     */
    public String refresh(String id, String actor) {
        return tx.execute(status -> {
            Map<String, Object> segment = db.one(
                    "SELECT * FROM li_member_segment WHERE id=? AND delete_flag=0 FOR UPDATE", id);
            require(segment != null && truth(segment.get("enabled")), "分群不存在或已暂停");
            Rule rule = JSON.parseObject(segment.get("rule_json").toString(), Rule.class);
            taxonomy.validateRule(rule);
            rules.compile(rule, batch(), LocalDate.now(ZONE));
            Map<String, Object> existing = db.one(
                    "SELECT id FROM li_member_audience_snapshot WHERE segment_id=? AND rule_version=? AND status IN (?,?) LIMIT 1",
                    id, segment.get("rule_version"), Status.PENDING, Status.RUNNING);
            if (existing != null) {
                return existing.get("id").toString();
            }
            String snapshotId = db.id();
            db.update(
                    "INSERT INTO li_member_audience_snapshot(id, source_json, segment_id, rule_version, created_by, status) VALUES (?,?,?,?,?,?)",
                    snapshotId, JSON.toJSONString(new Source("FILTER", null, rule)), id, segment.get("rule_version"), actor, Status.PENDING);
            return snapshotId;
        });
    }

    /**
     * 分页查询客户分群列表，附带当前已发布结果人数、版本差异及最近计算状态。
     *
     * @param keyword 分群名称关键词（可选）
     * @param page    页码
     * @param size    每页条数
     * @return 分群分页结果
     */
    public PageResult segments(String keyword, int page, int size) {
        StringBuilder sql = new StringBuilder(
                "SELECT s.*, a.member_count, a.rule_version result_version, a.complete_time, "
                        + "(SELECT x.status FROM li_member_audience_snapshot x WHERE x.segment_id=s.id ORDER BY x.create_time DESC, x.id DESC LIMIT 1) compute_status "
                        + "FROM li_member_segment s LEFT JOIN li_member_audience_snapshot a ON a.id=s.snapshot_id WHERE s.delete_flag=0");
        List<Object> args = new ArrayList<>();
        if (keyword != null && !keyword.isBlank()) {
            sql.append(" AND s.name LIKE ?");
            args.add("%" + keyword + "%");
        }
        return db.page(sql.toString(), args, page, size);
    }

    /**
     * 查询单个分群最近 100 条计算记录。
     *
     * @param segmentId 分群主键 ID
     * @return 计算记录列表
     */
    public List<Map<String, Object>> segmentRuns(String segmentId) {
        return db.list(
                "SELECT * FROM li_member_audience_snapshot WHERE segment_id=? ORDER BY create_time DESC, id DESC LIMIT 100",
                segmentId);
    }

    /**
     * 逻辑删除客户分群；存在运行中的计算或运营任务时拒绝删除。
     *
     * @param id 分群主键 ID
     */
    public void delete(String id) {
        tx.executeWithoutResult(status -> {
            require(db.one("SELECT id FROM li_member_segment WHERE id=? AND delete_flag=0 FOR UPDATE", id) != null,
                    "分群不存在");
            long runningOwn = db.count(
                    "SELECT COUNT(*) FROM li_member_audience_snapshot a WHERE a.segment_id=? "
                            + "AND (a.status IN ('PENDING','RUNNING') OR EXISTS (SELECT 1 FROM li_member_operation_task t WHERE t.snapshot_id=a.id AND t.status IN ('PENDING','RUNNING')))",
                    id);
            require(runningOwn == 0, "分群存在运行中的任务");
            long runningRef = db.count(
                    "SELECT COUNT(*) FROM li_member_operation_task t JOIN li_member_audience_snapshot a ON t.snapshot_id=a.id "
                            + "WHERE t.status IN ('PENDING','RUNNING') AND JSON_SEARCH(a.source_json,'one',?) IS NOT NULL",
                    id);
            require(runningRef == 0, "分群存在运行中的任务");
            db.update("UPDATE li_member_segment SET delete_flag=1 WHERE id=?", id);
        });
    }

    /**
     * 批量消费待计算的名单快照（每次最多 10 份）；每份在独立事务内写入并发布，失败回滚不残留半份名单。
     */
    public void drainSnapshots() {
        List<Map<String, Object>> pendingList = db.list(
                "SELECT id FROM li_member_audience_snapshot WHERE status=? ORDER BY id LIMIT 10",
                Status.PENDING);
        for (Map<String, Object> row : pendingList) {
            String snapshotId = row.get("id").toString();
            try {
                tx.executeWithoutResult(status -> computeSnapshot(snapshotId));
            } catch (Exception e) {
                db.update(
                        "UPDATE li_member_audience_snapshot SET status=?, error_message=?, complete_time=NOW() WHERE id=? AND status=?",
                        Status.FAILED, message(e), snapshotId, Status.PENDING);
            }
        }
    }

    /**
     * 在单事务内锁定并执行单份名单快照计算，成功后仅在规则版本一致时更新分群发布指针。
     *
     * @param snapshotId 快照主键 ID
     */
    private void computeSnapshot(String snapshotId) {
        Map<String, Object> snapshot = db.one(
                "SELECT * FROM li_member_audience_snapshot WHERE id=? FOR UPDATE", snapshotId);
        if (snapshot == null || !Status.PENDING.equals(snapshot.get("status"))) {
            return;
        }
        db.update("UPDATE li_member_audience_snapshot SET status=?, error_message=NULL WHERE id=?",
                Status.RUNNING, snapshotId);
        String batchId = batch();
        Source source = JSON.parseObject(snapshot.get("source_json").toString(), Source.class);
        Predicate predicate = source(source, batchId);
        List<Object> params = new ArrayList<>();
        params.add(snapshotId);
        params.addAll(predicate.args());
        db.update(
                "INSERT INTO li_member_audience_member(snapshot_id, member_id) SELECT ?, m.id FROM li_member m WHERE " + predicate.sql(),
                params.toArray());
        db.update(
                "UPDATE li_member_audience_snapshot SET status=?, batch_id=?, "
                        + "member_count=(SELECT COUNT(*) FROM li_member_audience_member WHERE snapshot_id=?), complete_time=NOW() WHERE id=?",
                Status.SUCCESS, batchId, snapshotId, snapshotId);
        if (snapshot.get("segment_id") != null) {
            db.update(
                    "UPDATE li_member_segment SET snapshot_id=?, dependency_error=NULL WHERE id=? AND rule_version=? AND enabled=1 AND delete_flag=0",
                    snapshotId, snapshot.get("segment_id"), snapshot.get("rule_version"));
        }
    }

    /**
     * 查询所有启用且未删除的分群 ID，供每日定时刷新使用。
     *
     * @return 启用分群 ID 列表
     */
    public List<String> listEnabledSegmentIds() {
        return db.list("SELECT id FROM li_member_segment WHERE enabled=1 AND delete_flag=0 ORDER BY id")
                .stream()
                .map(row -> row.get("id").toString())
                .toList();
    }

    /**
     * 记录每日刷新时分群依赖校验失败原因。
     *
     * @param segmentId 分群主键 ID
     * @param error     截断后的错误信息
     */
    public void recordDependencyError(String segmentId, String error) {
        db.update("UPDATE li_member_segment SET dependency_error=? WHERE id=?", error, segmentId);
    }

    /**
     * 手工重试失败名单，保留原来源与规则版本。
     *
     * @param id 快照主键 ID
     */
    public void retrySnapshot(String id) {
        require(db.update(
                "UPDATE li_member_audience_snapshot SET status=?, error_message=NULL WHERE id=? AND status=?",
                Status.PENDING, id, Status.FAILED) == 1,
                "只能重试失败名单");
    }

    /**
     * 读取数据库布尔值，兼容 JDBC bit/tinyint 返回值。
     *
     * @param value 数据库列值
     * @return 是否为真
     */
    public static boolean truth(Object value) {
        return Boolean.TRUE.equals(value) || (value instanceof Number number && number.intValue() == 1);
    }

    /**
     * 截断异常信息至 300 字符以内，防止数据库字段溢出。
     *
     * @param e 异常对象
     * @return 可落库的错误摘要
     */
    public static String message(Exception e) {
        String value = e.getMessage() == null ? "任务执行失败" : e.getMessage();
        return value.substring(0, Math.min(300, value.length()));
    }
}
