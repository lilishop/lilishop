package cn.lili.modules.member.classification;

import cn.lili.modules.member.mapper.MemberClassificationMapper;
import cn.lili.modules.member.service.MemberGroupUserService;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.service.MemberCouponService;
import cn.lili.modules.promotion.support.CouponReceiveSupport;
import cn.lili.modules.promotion.tools.PromotionTools;
import com.alibaba.fastjson2.JSON;
import com.alibaba.fastjson2.JSONObject;
import lombok.RequiredArgsConstructor;
import org.springframework.dao.DuplicateKeyException;
import org.springframework.stereotype.Service;
import org.springframework.transaction.support.TransactionTemplate;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;

import static cn.lili.modules.member.classification.ClassificationModels.Action;
import static cn.lili.modules.member.classification.ClassificationModels.Operation;
import static cn.lili.modules.member.classification.ClassificationModels.PageResult;
import static cn.lili.modules.member.classification.ClassificationModels.Rule;
import static cn.lili.modules.member.classification.ClassificationModels.Status;
import static cn.lili.modules.member.classification.ClassificationRules.ids;
import static cn.lili.modules.member.classification.ClassificationRules.require;

/**
 * 固定名单的分组、标签与平台券运营任务服务，共用幂等键及逐客户执行明细。
 * 每位客户单独事务，权益、库存和成功明细同时提交；重试仅处理失败项。
 * 名单变化不影响已创建任务，客户失效时跳过，禁止空名单或非法目标扩大范围。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@Service
@RequiredArgsConstructor
public class ClassificationOperationService {

    private static final List<String> IGNORED_COUPON_FIELDS = List.of(
            "receivedNum", "publishNum", "updateTime", "updateBy", "createTime", "createBy", "promotionStatus");

    private final MemberClassificationMapper db;
    private final ClassificationAudienceService audiences;
    private final ClassificationTaxonomyService taxonomy;
    private final MemberGroupUserService groups;
    private final MemberCouponService coupons;
    private final CouponReceiveSupport couponReceive;
    private final TransactionTemplate tx;

    /**
     * 校验操作动作与目标对象合法性；发行量原子扣减由现有券服务负责。
     *
     * @param action  操作类型
     * @param targets 目标分组、标签或平台券 ID 列表
     */
    private void validate(String action, List<String> targets) {
        require(action != null && Action.ALL.contains(action), "操作类型不支持");
        if (Action.COUPON.equals(action)) {
            require(targets.size() == 1, "一期每次只能发一种优惠券");
            Coupon coupon = couponReceive.getById(targets.getFirst());
            require(coupon != null && PromotionTools.PLATFORM_ID.equals(coupon.getStoreId()), "仅支持平台优惠券");
            require("START".equals(coupon.getPromotionStatus()), "优惠券未开始或已结束");
            return;
        }
        String referenceType = action.startsWith("GROUP") ? "GROUP" : "TAG";
        boolean requireEnabled = action.endsWith("ADD");
        for (String id : targets) {
            taxonomy.lockReference(referenceType, id, requireEnabled);
        }
    }

    /**
     * 创建批量运营任务并生成逐客户待执行明细；幂等键在同一操作者范围唯一，同键不同参数明确拒绝。
     *
     * @param dto   批量运营请求
     * @param actor 操作管理员 ID
     * @return 任务主键 ID
     */
    public String create(Operation dto, String actor) {
        try {
            return tx.execute(status -> {
                require(dto.requestKey() != null && dto.requestKey().matches("[A-Za-z0-9_-]{1,64}"), "请求键不合法");
                List<String> targets = ids(dto.targetIds());
                String payload = JSON.toJSONString(dto);
                Map<String, Object> existing = db.one(
                        "SELECT * FROM li_member_operation_task WHERE created_by=? AND request_key=?",
                        actor, dto.requestKey());
                if (existing != null) {
                    require(sameJson(payload, existing.get("request_json")), "请求键已用于其他操作");
                    return existing.get("id").toString();
                }
                validate(dto.action(), targets);
                Map<String, Object> snapshot = audiences.snapshotInfo(dto.snapshotId());
                require(Status.SUCCESS.equals(snapshot.get("status")), "名单尚未计算成功");
                require(((Number) snapshot.get("member_count")).longValue() > 0, "名单为空，不能创建运营任务");
                if (snapshot.get("segment_id") != null) {
                    Map<String, Object> segment = db.one(
                            "SELECT * FROM li_member_segment WHERE id=? AND enabled=1 AND delete_flag=0 AND snapshot_id=? AND rule_version=?",
                            snapshot.get("segment_id"), dto.snapshotId(), snapshot.get("rule_version"));
                    require(segment != null, "分群已修改或暂停，请重新选择");
                    taxonomy.validateRule(JSON.parseObject(segment.get("rule_json").toString(), Rule.class));
                }
                long freshCount = db.count(
                        "SELECT COUNT(*) FROM li_member_audience_snapshot WHERE id=? AND complete_time>=DATE_SUB(NOW(), INTERVAL 48 HOUR)",
                        dto.snapshotId());
                require(freshCount == 1, "名单已超过48小时，请重新生成");
                String couponSnapshot = Action.COUPON.equals(dto.action()) ? couponFingerprint(dto.targetIds().getFirst()) : null;
                String taskId = db.id();
                db.update(
                        "INSERT INTO li_member_operation_task(id, snapshot_id, action, target_ids, request_key, request_json, coupon_snapshot, created_by, status) "
                                + "VALUES (?,?,?,?,?,?,?,?,?)",
                        taskId, dto.snapshotId(), dto.action(), JSON.toJSONString(targets),
                        dto.requestKey(), payload, couponSnapshot, actor, Status.PENDING);
                db.update(
                        "INSERT INTO li_member_operation_detail(task_id, member_id, status) "
                                + "SELECT ?, member_id, ? FROM li_member_audience_member WHERE snapshot_id=?",
                        taskId, Status.PENDING, dto.snapshotId());
                return taskId;
            });
        } catch (DuplicateKeyException e) {
            Map<String, Object> existing = db.one(
                    "SELECT id, request_json FROM li_member_operation_task WHERE created_by=? AND request_key=?",
                    actor, dto.requestKey());
            require(existing != null && sameJson(JSON.toJSONString(dto), existing.get("request_json")), "请求键已用于其他操作");
            return existing.get("id").toString();
        }
    }

    /**
     * 分页查询公共运营任务及成功/失败/跳过汇总计数。
     *
     * @param page 页码
     * @param size 每页条数
     * @return 任务分页结果
     */
    public PageResult tasks(int page, int size) {
        String sql = "SELECT t.*, "
                + "(SELECT COUNT(*) FROM li_member_operation_detail d WHERE d.task_id=t.id) total_count, "
                + "(SELECT COUNT(*) FROM li_member_operation_detail d WHERE d.task_id=t.id AND d.status='SUCCESS') success_count, "
                + "(SELECT COUNT(*) FROM li_member_operation_detail d WHERE d.task_id=t.id AND d.status='FAILED') failed_count, "
                + "(SELECT COUNT(*) FROM li_member_operation_detail d WHERE d.task_id=t.id AND d.status='SKIPPED') skipped_count "
                + "FROM li_member_operation_task t";
        return db.page(sql, List.of(), page, size);
    }

    /**
     * 分页查询单个运营任务的逐客户执行明细。
     *
     * @param taskId 任务主键 ID
     * @param page   页码
     * @param size   每页条数
     * @return 逐客户执行明细分页
     */
    public PageResult details(String taskId, int page, int size) {
        return db.page(
                "SELECT CONCAT(d.task_id,'_',d.member_id) id, d.* FROM li_member_operation_detail d WHERE d.task_id=?",
                List.of(taskId), page, size);
    }

    /**
     * 校验非发券任务后重试失败项，禁止通过普通权限入口重试发券任务。
     *
     * @param taskId 任务主键 ID
     */
    public void retryNonCoupon(String taskId) {
        require(db.count("SELECT COUNT(*) FROM li_member_operation_task WHERE id=? AND action<>?", taskId, Action.COUPON) == 1,
                "请使用发券重试入口");
        retry(taskId);
    }

    /**
     * 校验发券任务后重试失败项。
     *
     * @param taskId 任务主键 ID
     */
    public void retryCoupon(String taskId) {
        require(db.count("SELECT COUNT(*) FROM li_member_operation_task WHERE id=? AND action=?", taskId, Action.COUPON) == 1,
                "发券任务不存在");
        retry(taskId);
    }

    /**
     * 重置已结束失败/部分失败任务中的失败明细为待处理；成功与跳过项保持原状。
     *
     * @param taskId 任务主键 ID
     */
    public void retry(String taskId) {
        tx.executeWithoutResult(status -> {
            Map<String, Object> task = db.one("SELECT * FROM li_member_operation_task WHERE id=? FOR UPDATE", taskId);
            require(task != null && Set.of(Status.PARTIAL, Status.FAILED).contains(task.get("status")),
                    "只能重试已结束的失败任务");
            db.update(
                    "UPDATE li_member_operation_detail SET status=?, error_message=NULL WHERE task_id=? AND status=?",
                    Status.PENDING, taskId, Status.FAILED);
            db.update(
                    "UPDATE li_member_operation_task SET status=?, complete_time=NULL WHERE id=?",
                    Status.PENDING, taskId);
        });
    }

    /**
     * 批量消费待执行及中断恢复中的运营任务（每次最多 5 个任务、每任务最多 200 位客户）；
     * 每位客户独立事务提交，全部明细结束后汇总为 SUCCESS / PARTIAL / FAILED。
     */
    public void drain() {
        List<Map<String, Object>> activeTasks = db.list(
                "SELECT * FROM li_member_operation_task WHERE status IN (?,?) ORDER BY id LIMIT 5",
                Status.PENDING, Status.RUNNING);
        for (Map<String, Object> task : activeTasks) {
            String taskId = task.get("id").toString();
            db.update("UPDATE li_member_operation_task SET status=? WHERE id=?", Status.RUNNING, taskId);
            List<Map<String, Object>> pendingDetails = db.list(
                    "SELECT member_id FROM li_member_operation_detail WHERE task_id=? AND status=? ORDER BY member_id LIMIT 200",
                    taskId, Status.PENDING);
            for (Map<String, Object> detail : pendingDetails) {
                String memberId = detail.get("member_id").toString();
                try {
                    tx.executeWithoutResult(status -> executeMember(task, memberId));
                } catch (Exception e) {
                    db.update(
                            "UPDATE li_member_operation_detail SET status=?, attempts=attempts+1, error_message=? "
                                    + "WHERE task_id=? AND member_id=? AND status=?",
                            Status.FAILED, ClassificationAudienceService.message(e), taskId, memberId, Status.PENDING);
                }
            }
            finalizeTaskIfCompleted(taskId);
        }
    }

    /**
     * 当任务无待处理明细时，根据成功/跳过/失败计数落定最终状态（全失败记 FAILED，部分失败记 PARTIAL，无失败记 SUCCESS）。
     *
     * @param taskId 任务主键 ID
     */
    private void finalizeTaskIfCompleted(String taskId) {
        if (db.count("SELECT COUNT(*) FROM li_member_operation_detail WHERE task_id=? AND status=?", taskId, Status.PENDING) > 0) {
            return;
        }
        long failedCount = db.count("SELECT COUNT(*) FROM li_member_operation_detail WHERE task_id=? AND status=?", taskId, Status.FAILED);
        String finalStatus = Status.SUCCESS;
        if (failedCount > 0) {
            long nonFailedCount = db.count(
                    "SELECT COUNT(*) FROM li_member_operation_detail WHERE task_id=? AND status IN (?,?)",
                    taskId, Status.SUCCESS, Status.SKIPPED);
            finalStatus = nonFailedCount == 0 ? Status.FAILED : Status.PARTIAL;
        }
        db.update("UPDATE li_member_operation_task SET status=?, complete_time=NOW() WHERE id=?", finalStatus, taskId);
    }

    /**
     * 单客户独立事务执行：先锁明细与客户行，客户失效自动跳过，否则执行动作并原子记录结果。
     *
     * @param task     任务记录
     * @param memberId 客户主键 ID
     */
    private void executeMember(Map<String, Object> task, String memberId) {
        String taskId = task.get("id").toString();
        Map<String, Object> detail = db.one(
                "SELECT * FROM li_member_operation_detail WHERE task_id=? AND member_id=? FOR UPDATE",
                taskId, memberId);
        if (detail == null || !Status.PENDING.equals(detail.get("status"))) {
            return;
        }
        Map<String, Object> member = db.one(
                "SELECT * FROM li_member WHERE id=? AND delete_flag=0 AND disabled=1 FOR UPDATE",
                memberId);
        if (member == null) {
            db.update(
                    "UPDATE li_member_operation_detail SET status=?, error_message='客户已注销或禁用' WHERE task_id=? AND member_id=?",
                    Status.SKIPPED, taskId, memberId);
            return;
        }
        String action = task.get("action").toString();
        List<String> targets = JSON.parseArray(task.get("target_ids").toString(), String.class);
        validate(action, targets);
        String memberCouponId = null;
        for (String target : targets) {
            switch (action) {
                case Action.GROUP_ADD -> groups.updateGroupUsers(target, List.of(memberId));
                case Action.GROUP_REMOVE -> groups.removeByGroupAndMember(target, memberId);
                case Action.TAG_ADD -> db.update(
                        "INSERT INTO li_member_tag_relation(tag_id, member_id, created_by) VALUES (?,?,?) "
                                + "ON DUPLICATE KEY UPDATE delete_flag=0, update_time=NOW()",
                        target, memberId, task.get("created_by"));
                case Action.TAG_REMOVE -> db.update(
                        "UPDATE li_member_tag_relation SET delete_flag=1, update_time=NOW() WHERE tag_id=? AND member_id=?",
                        target, memberId);
                case Action.COUPON -> {
                    db.one("SELECT id FROM li_coupon WHERE id=? FOR UPDATE", target);
                    require(sameJson(couponFingerprint(target), task.get("coupon_snapshot")),
                            "优惠券配置已修改，请新建任务，不能改变原发券依据");
                    memberCouponId = coupons.grantClassificationCoupon(
                            target, memberId, Objects.toString(member.get("nick_name"), "")).getId();
                }
                default -> throw new IllegalArgumentException("未知内部操作");
            }
        }
        db.update(
                "UPDATE li_member_operation_detail SET status=?, attempts=attempts+1, error_message=NULL, "
                        + "member_coupon_id=?, complete_time=NOW() WHERE task_id=? AND member_id=?",
                Status.SUCCESS, memberCouponId, taskId, memberId);
    }

    /**
     * 固定优惠券业务配置指纹，忽略发行库存计数及更新时间；配置变更后旧任务拒绝按新规则发券。
     *
     * @param couponId 优惠券模板 ID
     * @return 规范化后的业务配置 JSON
     */
    private String couponFingerprint(String couponId) {
        return couponBusinessJson(JSON.toJSONString(couponReceive.getById(couponId)));
    }

    /**
     * 移除发行量与审计时间等允许变化的字段并按键排序，保证快照可比。
     *
     * @param serialized 序列化后的优惠券 JSON
     * @return 仅包含核心业务配置的规范 JSON
     */
    static String couponBusinessJson(String serialized) {
        JSONObject json = JSON.parseObject(serialized);
        for (String key : IGNORED_COUPON_FIELDS) {
            json.remove(key);
        }
        return JSON.toJSONString(new TreeMap<>(json));
    }

    /**
     * 按 JSON 结构比较（兼容 MySQL JSON 键重排与空白规范化）。
     *
     * @param expected 期望 JSON 字符串
     * @param actual   数据库存储的 JSON 对象或字符串
     * @return 结构是否完全一致
     */
    static boolean sameJson(String expected, Object actual) {
        return actual != null && Objects.equals(JSON.parse(expected), JSON.parse(actual.toString()));
    }
}
