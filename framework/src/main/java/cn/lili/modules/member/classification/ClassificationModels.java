package cn.lili.modules.member.classification;

import cn.lili.modules.member.entity.vo.MemberSearchVO;
import io.swagger.v3.oas.annotations.media.Schema;

import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 客户分类、条件圈选及运营任务的数据契约与状态常量；来源与操作均由服务端白名单校验。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
public final class ClassificationModels {

    private ClassificationModels() {
    }

    /**
     * 指标批次、名单快照及运营任务共用状态常量。
     * 状态流转：PENDING -> RUNNING -> SUCCESS / PARTIAL / FAILED；逐客户明细失效时记为 SKIPPED。
     *
     * @author Bulbasaur
     * @since 2026-11-30
     */
    public static final class Status {
        private Status() {
        }

        public static final String PENDING = "PENDING";
        public static final String RUNNING = "RUNNING";
        public static final String SUCCESS = "SUCCESS";
        public static final String PARTIAL = "PARTIAL";
        public static final String FAILED = "FAILED";
        public static final String SKIPPED = "SKIPPED";
    }

    /**
     * 批量运营动作白名单常量。
     * 其中 COUPON 必须走专用发券权限路径，禁止与普通分类关系维护混用。
     *
     * @author Bulbasaur
     * @since 2026-11-30
     */
    public static final class Action {
        private Action() {
        }

        public static final String GROUP_ADD = "GROUP_ADD";
        public static final String GROUP_REMOVE = "GROUP_REMOVE";
        public static final String TAG_ADD = "TAG_ADD";
        public static final String TAG_REMOVE = "TAG_REMOVE";
        public static final String COUPON = "COUPON";

        public static final Set<String> ALL = Set.of(GROUP_ADD, GROUP_REMOVE, TAG_ADD, TAG_REMOVE, COUPON);
    }

    /**
     * 客户标签维护参数。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    public record Taxonomy(
            @Schema(description = "标签主键，新增为空") String id,
            @Schema(description = "平台内名称，最多50字") String name,
            @Schema(description = "预留分类ID，未启用标签分类时默认0") String categoryId,
            @Schema(description = "是否启用；停用禁止新增关联") Boolean enabled) {
    }

    /**
     * 单项圈选条件。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    public record Condition(
            @Schema(description = "字段编码：GROUP分组、TAG标签、GRADE等级、REGISTER注册、LOGIN登录、BIRTHDAY生日、POINT积分、COUNT购买次数、AMOUNT净成交金额元、PURCHASE最近购买") String field,
            @Schema(description = "操作符：IN、ALL、NOT_IN、BETWEEN、RECENT、BEFORE、NEVER、MONTH、CURRENT") String operator,
            @Schema(description = "条件值；日期yyyy-MM-dd，金额元，天数为整数") List<String> values,
            @Schema(description = "交易统计周期天数，仅0累计、30、90、365") Integer period) {
    }

    /**
     * 平铺规则；不允许嵌套或客户端SQL。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    public record Rule(
            @Schema(description = "条件关系：AND全部满足、OR任一满足") String match,
            @Schema(description = "1至20项条件") List<Condition> conditions) {
    }

    /**
     * 分群维护参数。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    public record Segment(
            @Schema(description = "li_member_segment主键，新增为空") String id,
            @Schema(description = "分群名称，最多50字") String name,
            @Schema(description = "圈选规则及相对日期条件") Rule rule,
            @Schema(description = "是否启用每日刷新及新运营任务") Boolean enabled) {
    }

    /**
     * 统一名单来源；空ID名单绝不代表全部客户。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    public record Source(
            @Schema(description = "来源：IDS、GROUP、TAG、SEGMENT、FILTER") String type,
            @Schema(description = "客户、分组、标签或单个分群的ID集合") List<String> ids,
            @Schema(description = "FILTER来源使用的规则") Rule rule,
            @Schema(description = "原客户列表的基础筛选限制，与高级规则共同生效") MemberSearchVO filter) {

        /**
         * 无额外基础筛选的兼容构造。
         *
         * @param type 来源类型
         * @param ids  目标ID列表
         * @param rule 高级筛选规则
         */
        public Source(String type, List<String> ids, Rule rule) {
            this(type, ids, rule, null);
        }
    }

    /**
     * 批量运营参数；同一请求键对应唯一任务。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    public record Operation(
            @Schema(description = "li_member_audience_snapshot主键") String snapshotId,
            @Schema(description = "GROUP_ADD、GROUP_REMOVE、TAG_ADD、TAG_REMOVE、COUPON") String action,
            @Schema(description = "目标分组、标签或平台优惠券ID；COUPON只允许一个") List<String> targetIds,
            @Schema(description = "客户端生成的幂等请求键，最多64字") String requestKey) {
    }

    /**
     * 分页展示数据；不返回密码及完整手机号。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    public record PageResult(
            @Schema(description = "当前页记录") List<Map<String, Object>> records,
            @Schema(description = "同源筛选条件下的总数") long total,
            @Schema(description = "预览元数据：batchId指标批次、paymentCutoff支付截止、attributesCollectedAt属性读取时间；均为Asia/Shanghai业务时间") Map<String, Object> metadata) {

        /**
         * 普通维护列表无需附带指标元数据。
         *
         * @param records 当前页记录
         * @param total   总条数
         */
        public PageResult(List<Map<String, Object>> records, long total) {
            this(records, total, Map.of());
        }
    }

    /**
     * 服务端编译后的参数化SQL片段，不接收外部SQL。
     *
     * @author Bulbasaur
     * @since 2026-11-27
     */
    public record Predicate(
            @Schema(description = "内部白名单SQL片段") String sql,
            @Schema(description = "SQL参数绑定值，不能用于拼接SQL") List<Object> args) {
    }
}
