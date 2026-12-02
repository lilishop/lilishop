package cn.lili.modules.promotion.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.SnowFlake;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.mapper.MemberMapper;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.LotteryActivity;
import cn.lili.modules.promotion.entity.dos.LotteryPrize;
import cn.lili.modules.promotion.entity.dos.LotteryRecord;
import cn.lili.modules.promotion.mapper.LotteryActivityMapper;
import cn.lili.modules.promotion.mapper.LotteryPrizeMapper;
import cn.lili.modules.promotion.mapper.LotteryRecordMapper;
import cn.lili.modules.promotion.service.LotteryService;
import cn.lili.modules.promotion.support.LotteryGoodsSupport;
import cn.lili.modules.promotion.support.LotteryPrizeFulfillmentSupport;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.security.SecureRandom;
import java.time.Clock;
import java.time.LocalDate;
import java.time.ZoneId;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * 平台抽奖。按会员、活动、奖项、券模板或商品顺序加锁，积分、次数、库存和发奖共同提交。
 * 自然日采用北京时间；固定概率命中不可用奖品时落为谢谢参与，不重抽、不转移概率。
 * 发布后冻结奖池；同请求号始终返回原结果，失败回滚后可使用原请求号重试。
 * 积分扣奖、优惠券校验发放及商品领奖凭据履约委托 {@link LotteryPrizeFulfillmentSupport} 处理。
 *
 * @author Bulbasaur
 * @since 2026-11-14
 */
@Service
@RequiredArgsConstructor
public class LotteryServiceImpl implements LotteryService {

    private static final ZoneId ZONE = ZoneId.of("Asia/Shanghai");

    private final SecureRandom random = new SecureRandom();

    private Clock clock = Clock.system(ZONE);

    /** 抽奖活动持久层 */
    private final LotteryActivityMapper activities;

    /** 抽奖奖项持久层 */
    private final LotteryPrizeMapper prizes;

    /** 抽奖记录持久层 */
    private final LotteryRecordMapper records;

    /** 会员持久层 */
    private final MemberMapper members;

    /** 抽奖商品库存支撑组件 */
    private final LotteryGoodsSupport goods;

    /** 抽奖奖品履约支撑组件 */
    private final LotteryPrizeFulfillmentSupport fulfillment;

    /**
     * 供单元测试替换时钟以验证活动边界与北京时间日切。
     *
     * @param clock 测试时钟
     */
    void setClock(Clock clock) {
        this.clock = clock;
    }

    @Override
    public IPage<LotteryActivity> activities(PageVO page, boolean buyer) {
        var query = new LambdaQueryWrapper<LotteryActivity>()
                .orderByDesc(LotteryActivity::getCreateTime)
                .orderByDesc(LotteryActivity::getId);
        Date current = now();
        if (buyer) {
            query.eq(LotteryActivity::getEnabled, true)
                    .le(LotteryActivity::getStartTime, current)
                    .gt(LotteryActivity::getEndTime, current);
        }
        IPage<LotteryActivity> result = activities.selectPage(page(page), query);
        List<LotteryActivity> activityList = result.getRecords();
        if (activityList == null || activityList.isEmpty()) {
            return result;
        }
        List<String> activityIds = activityList.stream().map(LotteryActivity::getId).filter(Objects::nonNull).toList();
        List<LotteryPrize> allPrizes = activityIds.isEmpty()
                ? Collections.emptyList()
                : prizes.selectList(new LambdaQueryWrapper<LotteryPrize>()
                        .in(LotteryPrize::getActivityId, activityIds)
                        .orderByAsc(LotteryPrize::getSortOrder));
        Map<String, List<LotteryPrize>> prizesByActivity = (allPrizes == null ? Collections.<LotteryPrize>emptyList() : allPrizes)
                .stream()
                .collect(Collectors.groupingBy(LotteryPrize::getActivityId));
        for (LotteryActivity activity : activityList) {
            List<LotteryPrize> list = prizesByActivity.getOrDefault(activity.getId(), Collections.emptyList());
            if (buyer) {
                activity.setPrizes(list.stream().map(this::toBuyerPrizeView).toList());
            } else {
                activity.setPrizes(list);
            }
        }
        return result;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public LotteryActivity configure(LotteryActivity input) {
        require(input != null && text(input.getName(), 100) && input.getDescription() != null && input.getDescription().length() <= 2000,
                "请填写活动名称和规则说明（最多2000字）");
        require(input.getDailyLimit() != null && input.getDailyLimit() >= 1 && input.getDailyLimit() <= 100, "每日总次数须为1至100");
        validateParticipation(input);
        require(input.getStartTime() != null && input.getEndTime() != null && input.getStartTime().before(input.getEndTime()),
                "结束时间必须晚于开始时间");
        boolean creating = input.getId() == null || input.getId().isBlank();
        LotteryActivity row = creating ? new LotteryActivity() : activity(input.getId());
        require(!Boolean.TRUE.equals(row.getPublished()), "已发布活动不可修改规则，请新建活动");
        require(!input.getStartTime().before(now()), "开始时间不能早于当前时间");
        List<LotteryPrize> pool = input.getPrizes();
        require(pool != null && pool.size() >= 2 && pool.size() <= 8, "请配置2至8个奖项（含一个谢谢参与）");
        int weight = 0;
        int thanks = 0;
        for (LotteryPrize prize : pool) {
            require(prize != null && text(prize.getName(), 100)
                    && Set.of("POINTS", "COUPON", "GOODS", "THANKS").contains(Objects.requireNonNullElse(prize.getType(), "")),
                    "奖项名称或类型不合法");
            require(validPercentage(prize.getWeight()), "百分比必须为1至100的正整数");
            weight += prize.getWeight();
            if ("THANKS".equals(prize.getType())) {
                thanks++;
                require(prize.getWeight() > 0, "谢谢参与概率必须大于0");
            } else {
                require(prize.getTotal() != null && prize.getTotal() > 0, "中奖奖项库存必须大于0");
            }
            if ("POINTS".equals(prize.getType())) {
                require(prize.getPoints() != null && prize.getPoints() > 0 && prize.getPoints() <= 1000000,
                        "积分奖须为1至1000000整数积分");
            }
        }
        require(weight == 10000 && thanks == 1, "奖项概率必须合计10000万分点，且恰好包含一个谢谢参与");
        // 多张券按 ID 顺序加锁，避免不同活动配置出现相反模板锁顺序。
        pool.stream().filter(p -> "COUPON".equals(p.getType()))
                .map(LotteryPrize::getCouponId)
                .peek(id -> require(text(id, 64), "请选择平台活动券"))
                .distinct().sorted()
                .forEach(id -> fulfillment.validateCouponForConfig(id, now(), "请选择仍有效的平台活动券"));
        Map<String, GoodsSku> snapshots = new HashMap<>();
        pool.stream().filter(p -> "GOODS".equals(p.getType()))
                .map(LotteryPrize::getSkuId)
                .peek(id -> require(text(id, 64), "请选择商品规格"))
                .distinct().sorted()
                .forEach(id -> snapshots.put(id, goods.checkSku(id)));
        row.setParticipationMode(input.getParticipationMode());
        row.setCostPoints(input.getCostPoints());
        row.setName(input.getName().trim());
        row.setDescription(input.getDescription());
        row.setDailyLimit(input.getDailyLimit());
        row.setStartTime(input.getStartTime());
        row.setEndTime(input.getEndTime());
        row.setEnabled(false);
        row.setPublished(false);
        require((creating ? activities.insert(row) : activities.updateById(row)) == 1, "活动保存失败");
        if (!creating) {
            prizes.delete(new LambdaQueryWrapper<LotteryPrize>().eq(LotteryPrize::getActivityId, row.getId()));
        }
        List<LotteryPrize> saved = new ArrayList<>();
        for (int i = 0; i < pool.size(); i++) {
            LotteryPrize source = pool.get(i);
            LotteryPrize prize = new LotteryPrize();
            prize.setActivityId(row.getId());
            prize.setName(source.getName().trim());
            prize.setType(source.getType());
            prize.setWeight(source.getWeight());
            prize.setTotal("THANKS".equals(prize.getType()) ? 0 : source.getTotal());
            prize.setIssued(0);
            prize.setSortOrder(i);
            prize.setPoints("POINTS".equals(prize.getType()) ? source.getPoints() : 0L);
            prize.setCouponId("COUPON".equals(prize.getType()) ? source.getCouponId() : null);
            if ("GOODS".equals(prize.getType())) {
                GoodsSku sku = snapshots.get(source.getSkuId());
                prize.setSkuId(sku.getId());
                prize.setGoodsName(sku.getGoodsName());
                prize.setGoodsSpecs(sku.getSimpleSpecs());
                prize.setGoodsImage(sku.getThumbnail());
            }
            require(prizes.insert(prize) == 1, "奖项保存失败");
            saved.add(prize);
        }
        row.setPrizes(saved);
        return row;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void status(String id, boolean enabled) {
        LotteryActivity row = activity(id);
        if (enabled) {
            validateParticipation(row);
            require(row.getEndTime().after(now()), "活动已结束");
            List<LotteryPrize> pool = prizes.lockPool(id);
            require(pool.size() >= 2 && pool.stream().mapToInt(LotteryPrize::getWeight).sum() == 10000, "奖池配置不完整");
            // 未发布草稿按新规则校验；已经发布的奖池保留原概率，不因上下架改变历史活动规则。
            if (!Boolean.TRUE.equals(row.getPublished())) {
                require(pool.stream().allMatch(p -> validPercentage(p.getWeight())), "百分比必须为1至100的正整数");
            }
            pool.stream().filter(p -> "COUPON".equals(p.getType()))
                    .map(LotteryPrize::getCouponId).distinct().sorted()
                    .forEach(coupon -> fulfillment.validateCouponForConfig(coupon, now(), "奖池优惠券已失效"));
            pool.stream().filter(p -> "GOODS".equals(p.getType()))
                    .map(LotteryPrize::getSkuId).distinct().sorted()
                    .forEach(goods::checkSku);
            row.setPublished(true);
        }
        row.setEnabled(enabled);
        require(activities.updateById(row) == 1, "活动状态更新失败");
    }

    @Override
    public Map<String, Object> chances(String id, String member) {
        LotteryActivity row = activities.selectById(id);
        require(row != null, "抽奖活动不存在");
        validateParticipation(row);
        LocalDate day = now().toInstant().atZone(ZONE).toLocalDate();
        long used = used(id, member, day);
        long remaining = Math.max(0, row.getDailyLimit() - used);
        return Map.of("day", day.toString(), "used", used, "remaining", remaining,
                "freeRemaining", Math.max(0, freeLimit(row) - used),
                "nextCostPoints", remaining > 0 ? cost(row) : 0L);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public LotteryRecord draw(String id, String memberId, String requestId, long expectedPoints) {
        require(requestId != null && requestId.matches("[A-Za-z0-9-]{1,64}"), "抽奖请求号不合法");
        Member member = members.lockPointMember(memberId);
        require(member != null && Boolean.TRUE.equals(member.getDisabled()), "会员不存在或已禁用");
        LotteryRecord previous = records.findRequest(memberId, requestId);
        if (previous != null) {
            require(id.equals(previous.getActivityId()), "请求号已用于其他活动");
            return fulfillment.attachClaim(previous, now());
        }
        LotteryActivity row = activity(id);
        Date now = now();
        validateParticipation(row);
        require(Boolean.TRUE.equals(row.getEnabled()) && !now.before(row.getStartTime()) && now.before(row.getEndTime()),
                "活动未开始、已结束或已下架");
        LocalDate day = now.toInstant().atZone(ZONE).toLocalDate();
        long used = used(id, memberId, day);
        require(used < row.getDailyLimit(), "今日抽奖次数已用完");
        long charge = cost(row);
        require(expectedPoints == charge, "本次抽奖费用已变化，请确认后重试");
        require(member.getPoint() != null && member.getPoint() >= charge, "积分不足，无法参与本次抽奖");
        List<LotteryPrize> pool = prizes.lockPool(id);
        LotteryPrize selected = select(pool, random.nextInt(10000));
        LotteryPrize thanks = pool.stream().filter(p -> "THANKS".equals(p.getType()))
                .findFirst().orElseThrow(() -> error("奖池配置不完整"));
        if (!"THANKS".equals(selected.getType()) && selected.getIssued() >= selected.getTotal()) {
            selected = thanks;
        }
        Coupon coupon = null;
        if ("COUPON".equals(selected.getType())) {
            coupon = fulfillment.tryLockEligibleCoupon(selected.getCouponId(), memberId, now);
            if (coupon == null) {
                selected = thanks;
            }
        }
        LotteryRecord result = new LotteryRecord();
        result.setId(SnowFlake.getIdStr());
        GoodsSku reservedSku = null;
        if ("GOODS".equals(selected.getType())) {
            reservedSku = goods.reserve(selected.getSkuId(), result.getId());
            if (reservedSku == null) {
                selected = thanks;
            }
        }
        result.setActivityId(id);
        result.setActivityName(row.getName());
        result.setMemberId(memberId);
        result.setRequestId(requestId);
        result.setDrawDay(day);
        result.setPrizeId(selected.getId());
        result.setPrizeName(selected.getName());
        result.setPrizeType(selected.getType());
        result.setPoints(selected.getPoints());
        result.setConsumedPoints(charge);
        if (charge > 0) {
            fulfillment.chargeDrawPoints(member, charge, row.getName());
            // 积分服务可能复用一级缓存对象，重新当前读余额，不能对旧对象再手动扣减。
            member = members.lockPointMember(memberId);
        }
        if ("POINTS".equals(selected.getType())) {
            fulfillment.awardPoints(member, result);
        }
        if ("COUPON".equals(selected.getType())) {
            result.setMemberCouponId(fulfillment.issueCoupon(coupon, member, now, day));
        }
        if (!"THANKS".equals(selected.getType())) {
            selected.setIssued(selected.getIssued() + 1);
            require(prizes.updateById(selected) == 1, "奖品库存更新失败");
        }
        require(records.insert(result) == 1, "抽奖记录保存失败");
        if (reservedSku != null) {
            fulfillment.createClaim(result, selected, reservedSku, member, now);
        }
        return result;
    }

    @Override
    public IPage<LotteryRecord> records(PageVO page, String memberId, String activityId) {
        IPage<LotteryRecord> result = records.selectPage(page(page), new LambdaQueryWrapper<LotteryRecord>()
                .eq(memberId != null, LotteryRecord::getMemberId, memberId)
                .eq(activityId != null && !activityId.isBlank(), LotteryRecord::getActivityId, activityId)
                .orderByDesc(LotteryRecord::getCreateTime)
                .orderByDesc(LotteryRecord::getId));
        fulfillment.attachClaims(result.getRecords(), now());
        return result;
    }

    /**
     * 固定万分概率选择，不按剩余库存重新归一化。
     *
     * @param pool   有序奖池
     * @param ticket 0 至 9999 随机数
     * @return 命中奖项
     */
    static LotteryPrize select(List<LotteryPrize> pool, int ticket) {
        require(ticket >= 0 && ticket < 10000, "随机数超出范围");
        int cursor = 0;
        for (LotteryPrize prize : pool) {
            cursor += prize.getWeight();
            if (ticket < cursor) {
                return prize;
            }
        }
        throw error("奖池概率配置不完整");
    }

    /**
     * 取统一时钟的当前时刻，资格与次数使用同一业务时刻。
     *
     * @return 当前业务时刻
     */
    private Date now() {
        return Date.from(clock.instant());
    }

    /**
     * 构建受控分页，忽略外部动态排序。
     *
     * @param page 分页参数
     * @param <T>  记录类型
     * @return 安全分页
     */
    private <T> Page<T> page(PageVO page) {
        return new Page<>(Math.max(1, Objects.requireNonNullElse(page.getPageNumber(), 1)),
                Math.max(1, Math.min(100, Objects.requireNonNullElse(page.getPageSize(), 10))));
    }

    /**
     * 锁定并校验活动存在。
     *
     * @param id 活动 ID
     * @return 当前活动
     */
    private LotteryActivity activity(String id) {
        LotteryActivity row = activities.lock(id);
        require(row != null, "抽奖活动不存在");
        return row;
    }

    /**
     * 按北京时间统计当天使用次数，未中奖同样计数。
     *
     * @param id     抽奖活动 ID
     * @param member 会员 ID
     * @param day    北京时间自然日
     * @return 已完成抽奖次数
     */
    private long used(String id, String member, LocalDate day) {
        Long total = records.selectCount(new LambdaQueryWrapper<LotteryRecord>()
                .eq(LotteryRecord::getActivityId, id)
                .eq(LotteryRecord::getMemberId, member)
                .eq(LotteryRecord::getDrawDay, day));
        return total == null ? 0L : total;
    }

    /**
     * 校验新建、编辑及首次发布的百分比为正整数；存储仍使用万分点，不能通过接口绕过表单。
     *
     * @param weight 概率万分点，100 万分点等于 1%
     * @return 是否为 1 至 100 的整数百分比
     */
    private static boolean validPercentage(Integer weight) {
        return weight != null && weight >= 100 && weight <= 10000 && weight % 100 == 0;
    }

    /**
     * 校验必填文本长度。
     *
     * @param value 待校验文本
     * @param max   最大字符数
     * @return 是否非空且未超长
     */
    private static boolean text(String value, int max) {
        return value != null && !value.isBlank() && value.length() <= max;
    }

    /**
     * 不满足业务约束时终止并回滚。
     *
     * @param valid   是否满足业务约束
     * @param message 不满足时的业务说明
     */
    private static void require(boolean valid, String message) {
        if (!valid) {
            throw error(message);
        }
    }

    /**
     * 创建可展示的参数业务异常。
     *
     * @param message 可展示的业务说明
     * @return 参数业务异常
     */
    private static ServiceException error(String message) {
        return new ServiceException(ResultCode.PARAMS_ERROR, message);
    }

    /**
     * 校验参与方式及费用，首次发布后与奖池共同冻结。
     *
     * @param row 待保存或发布的活动
     */
    private void validateParticipation(LotteryActivity row) {
        require(Set.of("FREE", "POINTS").contains(Objects.requireNonNullElse(row.getParticipationMode(), "")), "请选择有效参与方式");
        require(row.getDailyLimit() != null && row.getDailyLimit() >= 1 && row.getDailyLimit() <= 100, "每日总次数须为1至100");
        require(row.getCostPoints() != null, "请设置抽奖积分");
        if ("FREE".equals(row.getParticipationMode())) {
            require(row.getCostPoints() == 0, "免费模式不设置积分费用");
        } else {
            require(row.getCostPoints() >= 1 && row.getCostPoints() <= 1000000, "每次消耗积分须为1至1000000的正整数");
        }
    }

    /**
     * 免费模式全部次数免费，积分模式没有免费额度。
     *
     * @param row 活动配置
     * @return 每日免费额度
     */
    private long freeLimit(LotteryActivity row) {
        return "FREE".equals(row.getParticipationMode()) ? row.getDailyLimit() : 0L;
    }

    /**
     * 按活动参与方式计算费用，免费模式为 0，积分模式每次固定扣分。
     *
     * @param row 活动配置
     * @return 本次消耗积分，免费为 0
     */
    private long cost(LotteryActivity row) {
        return "FREE".equals(row.getParticipationMode()) ? 0L : row.getCostPoints();
    }

    /**
     * 将奖品实体裁剪为买家公开视图，隐藏库存与内部券/SKU 关联字段。
     *
     * @param prize 原始奖项配置
     * @return 买家公开奖项视图
     */
    private LotteryPrize toBuyerPrizeView(LotteryPrize prize) {
        LotteryPrize view = new LotteryPrize();
        view.setId(prize.getId());
        view.setName(prize.getName());
        view.setType(prize.getType());
        view.setPoints(prize.getPoints());
        view.setSortOrder(prize.getSortOrder());
        view.setWeight(prize.getWeight());
        view.setGoodsName(prize.getGoodsName());
        view.setGoodsSpecs(prize.getGoodsSpecs());
        view.setGoodsImage(prize.getGoodsImage());
        return view;
    }
}
