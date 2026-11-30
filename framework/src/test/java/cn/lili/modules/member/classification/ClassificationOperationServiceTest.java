package cn.lili.modules.member.classification;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.member.mapper.MemberClassificationMapper;
import cn.lili.modules.member.service.MemberGroupUserService;
import cn.lili.modules.promotion.service.MemberCouponService;
import cn.lili.modules.promotion.support.CouponReceiveSupport;
import com.alibaba.fastjson2.JSON;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.Answers;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.support.SimpleTransactionStatus;
import org.springframework.transaction.support.TransactionTemplate;

import java.util.List;
import java.util.Map;

import static cn.lili.modules.member.classification.ClassificationModels.Action;
import static cn.lili.modules.member.classification.ClassificationModels.Operation;
import static cn.lili.modules.member.classification.ClassificationModels.Status;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.startsWith;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * 固定名单运营的重复提交、失败重试与资格门禁测试；事务管理器及存取层均模拟，不执行数据库操作。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
class ClassificationOperationServiceTest {

    private final MemberClassificationMapper db = mock(MemberClassificationMapper.class, invocation -> {
        if ("one".equals(invocation.getMethod().getName())) {
            return null;
        }
        return Answers.RETURNS_DEFAULTS.answer(invocation);
    });
    private final ClassificationAudienceService audience = mock(ClassificationAudienceService.class);
    private final ClassificationTaxonomyService taxonomy = mock(ClassificationTaxonomyService.class);
    private final MemberCouponService coupons = mock(MemberCouponService.class);
    private ClassificationOperationService service;

    /** 使用无数据库的事务管理器，直接执行服务分支。 */
    @BeforeEach
    void setUp() {
        PlatformTransactionManager manager = mock(PlatformTransactionManager.class);
        when(manager.getTransaction(any())).thenReturn(new SimpleTransactionStatus());
        service = new ClassificationOperationService(
                db, audience, taxonomy,
                mock(MemberGroupUserService.class),
                coupons, mock(CouponReceiveSupport.class),
                new TransactionTemplate(manager));
    }

    /** 构建人工打标请求。 */
    private Operation operation(String key) {
        return new Operation("snapshot-1", Action.TAG_ADD, List.of("tag-1"), key);
    }

    /** 相同请求返回原任务，不再次创建执行明细。 */
    @Test
    void sameRequestReturnsExistingTask() {
        Operation dto = operation("request-1");
        when(db.one(startsWith("SELECT * FROM li_member_operation_task"), any(), any()))
                .thenReturn(Map.of("id", "task-1", "request_json", JSON.toJSONString(dto)));
        assertEquals("task-1", service.create(dto, "operator"));
        verifyNoInteractions(audience);
        verify(db, never()).update(anyString(), any(Object[].class));
    }

    /** 同一幂等键换参数时拒绝，不能静默复用错误名单。 */
    @Test
    void reusedRequestWithOtherPayloadIsRejected() {
        when(db.one(startsWith("SELECT * FROM li_member_operation_task"), any(), any()))
                .thenReturn(Map.of("id", "task-1", "request_json", JSON.toJSONString(operation("different"))));
        assertThrows(ServiceException.class, () -> service.create(operation("request-1"), "operator"));
    }

    /** 数据库 JSON 标准化不应把相同请求判为不同，券金额改变则必须拒绝。 */
    @Test
    void jsonComparisonIgnoresOrderingButPreservesValues() {
        assertTrue(ClassificationOperationService.sameJson("{\"a\":1,\"b\":2}", "{ \"b\": 2, \"a\": 1 }"));
        assertFalse(ClassificationOperationService.sameJson("{\"price\":10}", "{\"price\":20}"));
    }

    /** 补发行量可以恢复库存失败任务，但不能借重试改变券面额。 */
    @Test
    void restockingDoesNotChangeCouponBusinessSnapshot() {
        String original = ClassificationOperationService.couponBusinessJson(
                "{\"price\":10,\"publishNum\":100,\"receivedNum\":100}");
        assertTrue(ClassificationOperationService.sameJson(original,
                ClassificationOperationService.couponBusinessJson("{\"price\":10,\"publishNum\":200,\"receivedNum\":101}")));
        assertFalse(ClassificationOperationService.sameJson(original,
                ClassificationOperationService.couponBusinessJson("{\"price\":20,\"publishNum\":200,\"receivedNum\":101}")));
    }

    /** 计算中的名单不能产生发放任务。 */
    @Test
    void unpublishedSnapshotIsRejected() {
        when(audience.snapshotInfo("snapshot-1")).thenReturn(Map.of("status", Status.PENDING));
        assertThrows(ServiceException.class, () -> service.create(operation("request-1"), "operator"));
    }

    /** 零人名单不产生误导性的成功任务。 */
    @Test
    void emptySnapshotIsRejected() {
        when(audience.snapshotInfo("snapshot-1")).thenReturn(Map.of("status", Status.SUCCESS, "member_count", 0L));
        assertThrows(ServiceException.class, () -> service.create(operation("request-1"), "operator"));
    }

    /** 已成功明细即使再次被工作队列枚举也不能再次发券。 */
    @Test
    void successfulDetailNeverGrantsAgain() {
        Map<String, Object> task = Map.of("id", "task-1", "action", Action.COUPON, "target_ids", "[\"coupon-1\"]");
        when(db.list(startsWith("SELECT * FROM li_member_operation_task"), eq(Status.PENDING), eq(Status.RUNNING)))
                .thenReturn(List.of(task));
        when(db.list(startsWith("SELECT member_id FROM li_member_operation_detail"), eq("task-1"), eq(Status.PENDING)))
                .thenReturn(List.of(Map.of("member_id", "member-1")));
        when(db.one(startsWith("SELECT * FROM li_member_operation_detail"), eq("task-1"), eq("member-1")))
                .thenReturn(Map.of("status", Status.SUCCESS));
        service.drain();
        verifyNoInteractions(coupons);
    }

    /** 客户被禁用后即使仍在固定名单中也只能跳过，不能发券。 */
    @Test
    void disabledSnapshotMemberIsSkipped() {
        Map<String, Object> task = Map.of("id", "task-1", "action", Action.COUPON, "target_ids", "[\"coupon-1\"]");
        when(db.list(startsWith("SELECT * FROM li_member_operation_task"), eq(Status.PENDING), eq(Status.RUNNING)))
                .thenReturn(List.of(task));
        when(db.list(startsWith("SELECT member_id FROM li_member_operation_detail"), eq("task-1"), eq(Status.PENDING)))
                .thenReturn(List.of(Map.of("member_id", "member-1")));
        when(db.one(startsWith("SELECT * FROM li_member_operation_detail"), eq("task-1"), eq("member-1")))
                .thenReturn(Map.of("status", Status.PENDING));
        service.drain();
        verifyNoInteractions(coupons);
        verify(db).update(contains("SET status=?"), eq(Status.SKIPPED), eq("task-1"), eq("member-1"));
    }

    /** 运行中的任务不允许重置失败项，防止并发重试扩大执行次数。 */
    @Test
    void runningTaskCannotBeRetried() {
        when(db.one(contains("FOR UPDATE"), eq("task-1"))).thenReturn(Map.of("status", Status.RUNNING));
        assertThrows(ServiceException.class, () -> service.retry("task-1"));
    }
}
