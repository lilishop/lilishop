package cn.lili.modules.member.classification;

import cn.lili.modules.member.entity.vo.MemberSearchVO;

import java.util.ArrayList;
import java.util.List;
import java.util.Set;

import static cn.lili.modules.member.classification.ClassificationModels.Predicate;
import static cn.lili.modules.member.classification.ClassificationRules.require;

/**
 * 原客户列表与全部筛选结果运营共用的基础条件编译器，防止只保存高级条件而遗漏手机号、分组等限制。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
public final class ClassificationMemberFilters {

    private ClassificationMemberFilters() {
    }

    /**
     * 编译基础筛选条件；状态仅允许原界面枚举（OPEN / CLOSE），所有业务值均采用参数绑定。
     *
     * @param filter 客户列表基础筛选参数
     * @return 参数化 SQL 条件片段
     */
    public static Predicate compile(MemberSearchVO filter) {
        List<String> clauses = new ArrayList<>(List.of("m.delete_flag=0"));
        List<Object> args = new ArrayList<>();
        if (filter == null) {
            return new Predicate(String.join(" AND ", clauses), args);
        }
        add(clauses, args, "m.id=?", filter.getId(), false);
        add(clauses, args, "m.username LIKE ?", filter.getUsername(), true);
        add(clauses, args, "m.nick_name LIKE ?", filter.getNickName(), true);
        add(clauses, args, "m.mobile LIKE ?", filter.getMobile(), true);
        add(clauses, args, "m.grade_id=?", filter.getGradeId(), false);
        if (filter.getMinPoint() != null) {
            require(filter.getMinPoint() >= 0, "积分不能为负数");
            clauses.add("m.point>=?");
            args.add(filter.getMinPoint());
        }
        if (filter.getMaxPoint() != null) {
            require(filter.getMaxPoint() >= 0 && (filter.getMinPoint() == null || filter.getMaxPoint() >= filter.getMinPoint()),
                    "积分区间不正确");
            clauses.add("m.point<=?");
            args.add(filter.getMaxPoint());
        }
        if (filter.getDisabled() != null && !filter.getDisabled().isBlank()) {
            require(Set.of("OPEN", "CLOSE").contains(filter.getDisabled()), "客户状态不合法");
            clauses.add("m.disabled=?");
            args.add("OPEN".equals(filter.getDisabled()) ? 1 : 0);
        }
        add(clauses, args,
                "EXISTS (SELECT 1 FROM li_member_group_user gu WHERE gu.member_id=m.id AND gu.delete_flag=0 AND gu.group_id=?)",
                filter.getGroupId(), false);
        add(clauses, args,
                "EXISTS (SELECT 1 FROM li_member_tag_relation tr WHERE tr.member_id=m.id AND tr.delete_flag=0 AND tr.tag_id=?)",
                filter.getTagId(), false);
        add(clauses, args,
                "EXISTS (SELECT 1 FROM li_member_audience_member am JOIN li_member_audience_snapshot a ON a.id=am.snapshot_id "
                        + "WHERE am.member_id=m.id AND a.status='SUCCESS' AND am.snapshot_id=?)",
                filter.getSnapshotId(), false);
        return new Predicate(String.join(" AND ", clauses), args);
    }

    /**
     * 仅将非空条件写入 SQL 与参数列表，LIKE 保留现有客户搜索的模糊匹配语义。
     *
     * @param clauses SQL 片段集合
     * @param args    参数绑定集合
     * @param sql     条件片段
     * @param value   条件值
     * @param like    是否按模糊匹配包裹通配符
     */
    private static void add(List<String> clauses, List<Object> args, String sql, String value, boolean like) {
        if (value != null && !value.isBlank()) {
            clauses.add(sql);
            args.add(like ? "%" + value + "%" : value);
        }
    }
}
