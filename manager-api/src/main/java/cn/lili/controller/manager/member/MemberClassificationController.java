package cn.lili.controller.manager.member;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.member.classification.ClassificationAudienceService;
import cn.lili.modules.member.classification.ClassificationMetricService;
import cn.lili.modules.member.classification.ClassificationModels.Action;
import cn.lili.modules.member.classification.ClassificationModels.Operation;
import cn.lili.modules.member.classification.ClassificationModels.Segment;
import cn.lili.modules.member.classification.ClassificationModels.Source;
import cn.lili.modules.member.classification.ClassificationModels.Taxonomy;
import cn.lili.modules.member.classification.ClassificationOperationService;
import cn.lili.modules.member.classification.ClassificationTaxonomyService;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import cn.lili.timetask.handler.impl.member.MemberClassificationExecute;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.DeleteMapping;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.RestController;

import static cn.lili.modules.member.classification.ClassificationRules.require;

/**
 * 平台客户分类与运营接口；读、维护、计算、发券路径分别授权，发券不能通过普通任务入口绕过。
 * 复用管理端鉴权与操作日志，不接收客户端操作者或店铺范围；所有数据存取均下沉至服务层。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@RestController
@RequestMapping("/manager/member/classification")
@Tag(name = "管理端，客户分类与运营")
@RequiredArgsConstructor
public class MemberClassificationController {

    private final ClassificationTaxonomyService taxonomy;
    private final ClassificationAudienceService audience;
    private final ClassificationOperationService operations;
    private final ClassificationMetricService metrics;
    private final MemberClassificationExecute execute;

    /**
     * 平台管理员身份校验，与路径权限共同生效。
     *
     * @return 当前平台管理员主键 ID
     */
    private String actor() {
        AuthUser user = UserContext.requireCurrentUser();
        require(user.getRole() == UserEnums.MANAGER, "仅平台管理员可操作");
        return user.getId();
    }

    /**
     * 分页查询客户标签列表。
     *
     * @param kind    分类类型（仅支持 tag）
     * @param keyword 名称关键词
     * @param page    页码
     * @param size    每页条数
     * @return 标签分页数据
     */
    @GetMapping("/read/taxonomy/{kind}")
    public ResultMessage<?> taxonomy(@PathVariable String kind,
                                     @RequestParam(required = false) String keyword,
                                     @RequestParam(defaultValue = "1") int page,
                                     @RequestParam(defaultValue = "20") int size) {
        actor();
        return ResultUtil.data(taxonomy.page(kind, keyword, page, size));
    }

    /**
     * 查询筛选及规则编辑器共用的分组、等级、标签候选项。
     *
     * @return 候选项集合
     */
    @GetMapping("/read/options")
    public ResultMessage<?> options() {
        actor();
        return ResultUtil.data(taxonomy.options());
    }

    /**
     * 新增或更新客户标签。
     *
     * @param kind 分类类型（仅支持 tag）
     * @param dto  标签参数
     * @return 标签主键 ID
     */
    @PostMapping("/maintain/taxonomy/{kind}")
    @SystemLogPoint(description = "维护客户标签分类", customerLog = "'类型:['+#kind+'],名称:['+#dto?.name()+']'")
    public ResultMessage<?> saveTaxonomy(@PathVariable String kind, @RequestBody Taxonomy dto) {
        return ResultUtil.data(taxonomy.save(kind, dto, actor()));
    }

    /**
     * 逻辑删除无客户关联与规则引用的客户标签。
     *
     * @param kind 分类类型（仅支持 tag）
     * @param id   标签主键 ID
     * @return 操作结果
     */
    @DeleteMapping("/maintain/taxonomy/{kind}/{id}")
    @SystemLogPoint(description = "删除客户标签分类", customerLog = "'类型:['+#kind+'],ID:['+#id+']'")
    public ResultMessage<?> deleteTaxonomy(@PathVariable String kind, @PathVariable String id) {
        actor();
        taxonomy.delete(kind, id);
        return ResultUtil.data(true);
    }

    /**
     * 分页查询客户分群列表。
     *
     * @param keyword 分群名称关键词
     * @param page    页码
     * @param size    每页条数
     * @return 分群分页数据
     */
    @GetMapping("/read/segments")
    public ResultMessage<?> segments(@RequestParam(required = false) String keyword,
                                     @RequestParam(defaultValue = "1") int page,
                                     @RequestParam(defaultValue = "20") int size) {
        actor();
        return ResultUtil.data(audience.segments(keyword, page, size));
    }

    /**
     * 查询单个分群最近 100 条计算记录。
     *
     * @param id 分群主键 ID
     * @return 计算记录列表
     */
    @GetMapping("/read/segments/{id}/runs")
    public ResultMessage<?> runs(@PathVariable String id) {
        actor();
        return ResultUtil.data(audience.segmentRuns(id));
    }

    /**
     * 新增或更新客户分群；启用状态保存后立即异步触发计算。
     *
     * @param dto 分群参数
     * @return 分群主键 ID
     */
    @PostMapping("/maintain/segments")
    @SystemLogPoint(description = "维护客户分群", customerLog = "'分群名称:['+#dto?.name()+']'")
    public ResultMessage<?> save(@RequestBody Segment dto) {
        String id = audience.save(dto, actor());
        execute.triggerAsync();
        return ResultUtil.data(id);
    }

    /**
     * 删除无运行中任务的分群。
     *
     * @param id 分群主键 ID
     * @return 操作结果
     */
    @DeleteMapping("/maintain/segments/{id}")
    @SystemLogPoint(description = "删除客户分群", customerLog = "'分群ID:['+#id+']'")
    public ResultMessage<?> delete(@PathVariable String id) {
        actor();
        audience.delete(id);
        return ResultUtil.data(true);
    }

    /**
     * 人数与客户样例预览；采用 POST 接收结构化条件，避免 GET 查询参数被 XSS 过滤转义 JSON 引号。
     *
     * @param source 客户来源定义
     * @param page   页码
     * @param size   每页条数
     * @return 预览人数、样例与数据时间元数据
     */
    @PostMapping("/read/preview")
    public ResultMessage<?> preview(@RequestBody Source source,
                                    @RequestParam(defaultValue = "1") int page,
                                    @RequestParam(defaultValue = "20") int size) {
        actor();
        return ResultUtil.data(audience.preview(source, page, size));
    }

    /**
     * 生成固定名单快照并立即异步触发计算。
     *
     * @param source 客户来源定义
     * @return 名单快照 ID
     */
    @PostMapping("/compute/snapshots")
    @SystemLogPoint(description = "生成客户运营名单", customerLog = "'来源类型:['+#source?.type()+']'")
    public ResultMessage<?> snapshot(@RequestBody Source source) {
        String id = audience.snapshot(source, actor());
        execute.triggerAsync();
        return ResultUtil.data(id);
    }

    /**
     * 查询名单快照状态及数据截止时间。
     *
     * @param id 快照主键 ID
     * @return 快照概要
     */
    @GetMapping("/read/snapshots/{id}")
    public ResultMessage<?> snapshot(@PathVariable String id) {
        actor();
        return ResultUtil.data(audience.snapshotInfo(id));
    }

    /**
     * 分页查询固定名单中的客户列表。
     *
     * @param id   快照主键 ID
     * @param page 页码
     * @param size 每页条数
     * @return 客户分页列表
     */
    @GetMapping("/read/snapshots/{id}/members")
    public ResultMessage<?> snapshotMembers(@PathVariable String id,
                                            @RequestParam(defaultValue = "1") int page,
                                            @RequestParam(defaultValue = "20") int size) {
        actor();
        return ResultUtil.data(audience.members(id, page, size));
    }

    /**
     * 重试失败的名单快照计算并立即触发消费。
     *
     * @param id 快照主键 ID
     * @return 操作结果
     */
    @PostMapping("/compute/snapshots/{id}/retry")
    public ResultMessage<?> retrySnapshot(@PathVariable String id) {
        actor();
        audience.retrySnapshot(id);
        execute.triggerAsync();
        return ResultUtil.data(true);
    }

    /**
     * 手动刷新指定启用分群并立即触发计算。
     *
     * @param id 分群主键 ID
     * @return 本次快照 ID
     */
    @PostMapping("/compute/segments/{id}")
    public ResultMessage<?> refresh(@PathVariable String id) {
        String snapshotId = audience.refresh(id, actor());
        execute.triggerAsync();
        return ResultUtil.data(snapshotId);
    }

    /**
     * 请求立即更新交易指标批次。
     *
     * @return 指标批次 ID
     */
    @PostMapping("/compute/metrics")
    public ResultMessage<?> metrics() {
        actor();
        String id = metrics.enqueue(false);
        execute.triggerAsync();
        return ResultUtil.data(id);
    }

    /**
     * 查询最近 10 条交易指标批次状态。
     *
     * @return 指标批次列表
     */
    @GetMapping("/read/metrics")
    public ResultMessage<?> metricStatus() {
        actor();
        return ResultUtil.data(metrics.recentBatches());
    }

    /**
     * 创建分组/标签批量维护任务（禁止通过此路径发券）。
     *
     * @param dto 批量运营参数
     * @return 任务主键 ID
     */
    @PostMapping("/maintain/tasks")
    @SystemLogPoint(description = "批量维护客户分类关系", customerLog = "'动作:['+#dto?.action()+'],名单:['+#dto?.snapshotId()+']'")
    public ResultMessage<?> createTask(@RequestBody Operation dto) {
        String currentActor = actor();
        require(!Action.COUPON.equals(dto.action()), "发券请使用专用权限入口");
        String id = operations.create(dto, currentActor);
        execute.triggerAsync();
        return ResultUtil.data(id);
    }

    /**
     * 发券专用权限入口，目标固定名单每人发放一张平台券。
     *
     * @param dto 发券任务参数
     * @return 任务主键 ID
     */
    @PostMapping("/grant/tasks")
    @SystemLogPoint(description = "客户名单批量发券", customerLog = "'名单:['+#dto?.snapshotId()+'],优惠券:['+#dto?.targetIds()+']'")
    public ResultMessage<?> grant(@RequestBody Operation dto) {
        String currentActor = actor();
        require(Action.COUPON.equals(dto.action()), "仅支持发券任务");
        String id = operations.create(dto, currentActor);
        execute.triggerAsync();
        return ResultUtil.data(id);
    }

    /**
     * 分页查询批量运营任务列表。
     *
     * @param page 页码
     * @param size 每页条数
     * @return 任务分页数据
     */
    @GetMapping("/read/tasks")
    public ResultMessage<?> tasks(@RequestParam(defaultValue = "1") int page,
                                  @RequestParam(defaultValue = "20") int size) {
        actor();
        return ResultUtil.data(operations.tasks(page, size));
    }

    /**
     * 分页查询单个运营任务的逐客户执行明细。
     *
     * @param id   任务主键 ID
     * @param page 页码
     * @param size 每页条数
     * @return 明细分页数据
     */
    @GetMapping("/read/tasks/{id}/details")
    public ResultMessage<?> taskDetails(@PathVariable String id,
                                        @RequestParam(defaultValue = "1") int page,
                                        @RequestParam(defaultValue = "20") int size) {
        actor();
        return ResultUtil.data(operations.details(id, page, size));
    }

    /**
     * 重试非发券任务的失败项（禁止重试发券任务）。
     *
     * @param id 任务主键 ID
     * @return 操作结果
     */
    @PostMapping("/maintain/tasks/{id}/retry")
    public ResultMessage<?> retry(@PathVariable String id) {
        actor();
        operations.retryNonCoupon(id);
        execute.triggerAsync();
        return ResultUtil.data(true);
    }

    /**
     * 重试发券任务的失败项。
     *
     * @param id 任务主键 ID
     * @return 操作结果
     */
    @PostMapping("/grant/tasks/{id}/retry")
    @SystemLogPoint(description = "重试客户名单发券", customerLog = "'任务ID:['+#id+']'")
    public ResultMessage<?> retryGrant(@PathVariable String id) {
        actor();
        operations.retryCoupon(id);
        execute.triggerAsync();
        return ResultUtil.data(true);
    }

    /**
     * 查询单个客户的分组、标签及已发布分群关系，供客户详情页展示。
     *
     * @param id 客户主键 ID
     * @return 客户分类摘要
     */
    @GetMapping("/read/members/{id}/classification")
    public ResultMessage<?> member(@PathVariable String id) {
        actor();
        return ResultUtil.data(taxonomy.memberClassification(id));
    }
}
