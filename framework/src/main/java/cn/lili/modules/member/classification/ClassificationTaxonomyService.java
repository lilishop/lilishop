package cn.lili.modules.member.classification;

import cn.lili.modules.member.mapper.MemberClassificationMapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import static cn.lili.modules.member.classification.ClassificationModels.PageResult;
import static cn.lili.modules.member.classification.ClassificationModels.Rule;
import static cn.lili.modules.member.classification.ClassificationModels.Condition;
import static cn.lili.modules.member.classification.ClassificationModels.Taxonomy;
import static cn.lili.modules.member.classification.ClassificationRules.ids;
import static cn.lili.modules.member.classification.ClassificationRules.require;

/**
 * 客户标签维护与统一分类对象校验服务，校验引用依赖并保留客户关联及操作记录。
 * 分组继续使用已有业务表；此服务只提供统一条件依赖校验与只读选项汇总，不复制分组维护逻辑。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@Service
@RequiredArgsConstructor
public class ClassificationTaxonomyService {

    private static final String DEFAULT_TAG_CATEGORY = "0";
    private final MemberClassificationMapper db;

    /**
     * 分页查询客户标签列表及有效关联客户数。
     *
     * @param kind    分类类型（仅支持 tag）
     * @param keyword 名称模糊关键词（可选）
     * @param page    页码（从 1 开始）
     * @param size    每页条数（1~100）
     * @return 标签分页结果
     */
    public PageResult page(String kind, String keyword, int page, int size) {
        String table = table(kind);
        StringBuilder sql = new StringBuilder(
                "SELECT t.*, (SELECT COUNT(*) FROM li_member_tag_relation r WHERE r.tag_id=t.id AND r.delete_flag=0) member_count "
                        + "FROM " + table + " t WHERE t.delete_flag=0");
        List<Object> args = new ArrayList<>();
        if (keyword != null && !keyword.isBlank()) {
            sql.append(" AND t.name LIKE ?");
            args.add("%" + keyword + "%");
        }
        return db.page(sql.toString(), args, page, size);
    }

    /**
     * 查询筛选及规则编辑器共用的分组、等级、标签候选项（每类上限 1000 条）。
     *
     * @return 包含 groups、grades、tags 的候选项映射
     */
    public Map<String, Object> options() {
        return Map.of(
                "groups", db.list("SELECT id, group_name name FROM li_member_group WHERE delete_flag=0 ORDER BY id LIMIT 1000"),
                "grades", db.list("SELECT id, grade_name name FROM li_member_grade WHERE delete_flag=0 ORDER BY id LIMIT 1000"),
                "tags", db.list("SELECT id, name, enabled FROM li_member_tag WHERE delete_flag=0 ORDER BY id LIMIT 1000")
        );
    }

    /**
     * 查询单个客户的分组、标签及已命中已发布分群，供客户详情页展示。
     *
     * @param memberId 客户主键 ID
     * @return 包含 groups、tags、segments 的分类摘要
     */
    public Map<String, Object> memberClassification(String memberId) {
        require(memberId != null && !memberId.isBlank(), "客户ID不能为空");
        return Map.of(
                "groups", db.list(
                        "SELECT g.id, g.group_name name FROM li_member_group g "
                                + "JOIN li_member_group_user r ON r.group_id=g.id "
                                + "WHERE r.member_id=? AND r.delete_flag=0 AND g.delete_flag=0",
                        memberId),
                "tags", db.list(
                        "SELECT t.id, t.name, t.enabled FROM li_member_tag t "
                                + "JOIN li_member_tag_relation r ON r.tag_id=t.id "
                                + "WHERE r.member_id=? AND r.delete_flag=0 AND t.delete_flag=0",
                        memberId),
                "segments", db.list(
                        "SELECT s.id, s.name, a.complete_time FROM li_member_segment s "
                                + "JOIN li_member_audience_snapshot a ON a.id=s.snapshot_id "
                                + "JOIN li_member_audience_member r ON r.snapshot_id=a.id "
                                + "WHERE r.member_id=? AND s.delete_flag=0 AND s.rule_version=a.rule_version",
                        memberId)
        );
    }

    /**
     * 新增或更新客户标签；平台内未删除标签名称唯一。
     *
     * @param kind  分类类型（仅支持 tag）
     * @param dto   标签维护参数
     * @param actor 操作管理员 ID
     * @return 保存后的标签主键 ID
     */
    @Transactional(rollbackFor = Exception.class)
    public String save(String kind, Taxonomy dto, String actor) {
        String table = table(kind);
        String normalizedName = name(dto.name());
        String id = dto.id() == null ? db.id() : dto.id();
        if (dto.id() != null) {
            lockReference("TAG", id, false);
        }
        long duplicate = db.count(
                "SELECT COUNT(*) FROM " + table + " WHERE delete_flag=0 AND name=? AND category_id=? AND id<>?",
                normalizedName, DEFAULT_TAG_CATEGORY, id);
        require(duplicate == 0, "标签名称已存在");
        boolean enabled = !Boolean.FALSE.equals(dto.enabled());
        if (dto.id() == null) {
            db.update("INSERT INTO " + table + " (id, name, category_id, enabled, created_by) VALUES (?,?,?,?,?)",
                    id, normalizedName, DEFAULT_TAG_CATEGORY, enabled, actor);
        } else {
            db.update("UPDATE " + table + " SET name=?, category_id=?, enabled=?, update_time=CURRENT_TIMESTAMP WHERE id=?",
                    normalizedName, DEFAULT_TAG_CATEGORY, enabled, id);
        }
        return id;
    }

    /**
     * 逻辑删除客户标签；存在客户关联、分群规则引用或运行中运营任务时拒绝删除。
     *
     * @param kind 分类类型（仅支持 tag）
     * @param id   标签主键 ID
     */
    @Transactional(rollbackFor = Exception.class)
    public void delete(String kind, String id) {
        String table = table(kind);
        lockReference("TAG", id, false);
        require(db.count("SELECT COUNT(*) FROM li_member_tag_relation WHERE tag_id=? AND delete_flag=0", id) == 0,
                "标签仍有关联客户，请先移除");
        require(db.count("SELECT COUNT(*) FROM li_member_segment WHERE delete_flag=0 AND JSON_SEARCH(rule_json,'one',?) IS NOT NULL", id) == 0,
                "标签被分群引用，请先修改规则");
        require(db.count("SELECT COUNT(*) FROM li_member_operation_task WHERE status IN ('PENDING','RUNNING') AND JSON_SEARCH(target_ids,'one',?) IS NOT NULL", id) == 0,
                "对象存在执行中的运营任务");
        db.update("UPDATE " + table + " SET delete_flag=1 WHERE id=?", id);
    }

    /**
     * 校验规则中引用的分组、标签、等级是否存在且可用；停用引用不会静默移除条件。
     *
     * @param rule 待校验规则
     */
    public void validateRule(Rule rule) {
        if (rule == null || rule.conditions() == null) {
            return;
        }
        for (Condition condition : rule.conditions()) {
            if (condition != null && Set.of("GROUP", "TAG", "GRADE").contains(condition.field())) {
                for (String id : ids(condition.values())) {
                    lockReference(condition.field(), id, true);
                }
            }
        }
    }

    /**
     * 锁定并校验分类对象的存在性与启用状态，与维护事务串行防并发删改。
     *
     * @param type           对象类型（TAG / GROUP / GRADE）
     * @param id             对象主键 ID
     * @param requireEnabled 为 true 时要求标签处于启用状态
     * @return 当前数据库行记录
     */
    public Map<String, Object> lockReference(String type, String id, boolean requireEnabled) {
        require(id != null && !id.isBlank(), "分类对象不能为空");
        String table = switch (type) {
            case "TAG" -> "li_member_tag";
            case "GROUP" -> "li_member_group";
            case "GRADE" -> "li_member_grade";
            default -> throw new IllegalArgumentException("内部分类类型错误");
        };
        Map<String, Object> row = db.one("SELECT * FROM " + table + " WHERE id=? AND delete_flag=0 FOR UPDATE", id);
        require(row != null, "分类对象不存在或已删除");
        if (requireEnabled && "TAG".equals(type)) {
            boolean enabled = Boolean.TRUE.equals(row.get("enabled")) || Objects.equals(row.get("enabled"), 1);
            require(enabled, "标签已停用，请修改条件");
        }
        return row;
    }

    /**
     * 校验并清理业务名称首尾空白（1~50 字）。
     *
     * @param value 原始名称
     * @return 规范化后的名称
     */
    public static String name(String value) {
        require(value != null && !value.isBlank() && value.trim().length() <= 50, "名称必填且不超过50字");
        return value.trim();
    }

    /**
     * 白名单解析维护表名，仅允许客户标签表。
     *
     * @param kind 分类类型
     * @return 物理表名
     */
    private String table(String kind) {
        require("tag".equals(kind), "分类类型不支持");
        return "li_member_tag";
    }
}
