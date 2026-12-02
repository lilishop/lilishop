package cn.lili.modules.promotion.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.promotion.support.LotteryGoodsSupport;
import cn.lili.modules.promotion.support.LotteryOrderSupport;
import cn.lili.modules.promotion.entity.dto.LotteryClaimReadyEvent;
import org.springframework.context.ApplicationEventPublisher;
import cn.lili.modules.member.entity.dos.*;
import cn.lili.modules.member.entity.enums.PointTypeEnum;
import cn.lili.modules.member.mapper.*;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.promotion.entity.dos.*;
import cn.lili.modules.promotion.entity.enums.MemberCouponStatusEnum;
import cn.lili.modules.promotion.mapper.*;
import cn.lili.modules.promotion.service.MemberCouponService;
import cn.lili.modules.promotion.service.LotteryService;
import cn.lili.modules.promotion.support.CouponReceiveSupport;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import java.security.SecureRandom;
import java.time.*;
import java.util.*;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * 平台抽奖。按会员、活动、奖项、券模板或商品顺序加锁，积分、次数、库存和发奖共同提交。
 * 自然日采用北京时间；固定概率命中不可用奖品时落为谢谢参与，不重抽、不转移概率。
 * 发布后冻结奖池；同请求号始终返回原结果，失败回滚后可使用原请求号重试。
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
    /** 会员服务 */
    private final MemberService memberService;
    /** 会员积分流水持久层 */
    private final MemberPointsHistoryMapper histories;
    /** 优惠券持久层 */
    private final CouponMapper couponLocks;
    /** 会员优惠券服务 */
    private final MemberCouponService memberCoupons;
    /** 优惠券领取支撑组件 */
    private final CouponReceiveSupport receive;
    /** 抽奖商品库存支撑组件 */
    private final LotteryGoodsSupport goods;
    /** 抽奖领奖记录持久层 */
    private final LotteryClaimMapper claims;
    /** 抽奖奖品订单支撑组件 */
    private final LotteryOrderSupport lotteryOrders;
    /** 应用事件发布器 */
    private final ApplicationEventPublisher events;

    /**
     * 供单元测试替换时钟以验证活动边界与北京时间日切。
     *
     * @param clock 测试时钟
     */
    void setClock(Clock clock) {
        this.clock = clock;
    }

    /**
     * 查询活动与奖池；买家仅查询有效上架活动，不返回库存及内部关联字段。
     *
     * @param page 分页参数
     * @param buyer 是否为买家查询；true返回公开奖池，false返回管理端完整配置
     * @return 活动及奖池分页
     */
    @Override
    public IPage<LotteryActivity> activities(PageVO page, boolean buyer) {
        var query = new LambdaQueryWrapper<LotteryActivity>().orderByDesc(LotteryActivity::getCreateTime).orderByDesc(LotteryActivity::getId);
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

    /**
     * 保存草稿；发布后不允许修改规则，防止历史次数和概率依据变化。
     *
     * @param input 草稿
     * @return 保存结果
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public LotteryActivity configure(LotteryActivity input) {
        require(input != null && text(input.getName(), 100) && input.getDescription() != null && input.getDescription().length() <= 2000,
                "请填写活动名称和规则说明（最多2000字）");
        require(input.getDailyLimit() != null && input.getDailyLimit() >= 1 && input.getDailyLimit() <= 100, "每日总次数须为1至100");
        validateParticipation(input);
        require(input.getStartTime() != null && input.getEndTime() != null && input.getStartTime().before(input.getEndTime()), "结束时间必须晚于开始时间");
        boolean creating = input.getId() == null || input.getId().isBlank();
        LotteryActivity row = creating ? new LotteryActivity() : activity(input.getId());
        require(!Boolean.TRUE.equals(row.getPublished()), "已发布活动不可修改规则，请新建活动");
        require(!input.getStartTime().before(now()), "开始时间不能早于当前时间");
        List<LotteryPrize> pool = input.getPrizes();
        require(pool != null && pool.size() >= 2 && pool.size() <= 8, "请配置2至8个奖项（含一个谢谢参与）");
        int weight = 0, thanks = 0;
        for (LotteryPrize prize : pool) {
            require(prize != null && text(prize.getName(), 100) && Set.of("POINTS", "COUPON", "GOODS", "THANKS").contains(Objects.requireNonNullElse(prize.getType(), "")), "奖项名称或类型不合法");
            require(validPercentage(prize.getWeight()), "百分比必须为1至100的正整数");
            weight += prize.getWeight();
            if ("THANKS".equals(prize.getType())) { thanks++; require(prize.getWeight() > 0, "谢谢参与概率必须大于0"); }
            else require(prize.getTotal() != null && prize.getTotal() > 0, "中奖奖项库存必须大于0");
            if ("POINTS".equals(prize.getType())) require(prize.getPoints() != null && prize.getPoints() > 0 && prize.getPoints() <= 1000000, "积分奖须为1至1000000整数积分");
        }
        require(weight == 10000 && thanks == 1, "奖项概率必须合计10000万分点，且恰好包含一个谢谢参与");
        // 多张券按ID顺序加锁，避免不同活动配置出现相反模板锁顺序。
        pool.stream().filter(p -> "COUPON".equals(p.getType())).map(LotteryPrize::getCouponId).peek(id -> require(text(id, 64), "请选择平台活动券"))
            .distinct().sorted().forEach(id -> require(validCoupon(couponLocks.lockCoupon(id), now(), false), "请选择仍有效的平台活动券"));
        Map<String, GoodsSku> snapshots = new HashMap<>();
        pool.stream().filter(p -> "GOODS".equals(p.getType())).map(LotteryPrize::getSkuId).peek(id -> require(text(id, 64), "请选择商品规格"))
                .distinct().sorted().forEach(id -> snapshots.put(id, goods.checkSku(id)));
        row.setParticipationMode(input.getParticipationMode()); row.setCostPoints(input.getCostPoints());
        row.setName(input.getName().trim()); row.setDescription(input.getDescription()); row.setDailyLimit(input.getDailyLimit());
        row.setStartTime(input.getStartTime()); row.setEndTime(input.getEndTime()); row.setEnabled(false); row.setPublished(false);
        require((creating ? activities.insert(row) : activities.updateById(row)) == 1, "活动保存失败");
        if (!creating) prizes.delete(new LambdaQueryWrapper<LotteryPrize>().eq(LotteryPrize::getActivityId, row.getId()));
        List<LotteryPrize> saved = new ArrayList<>();
        for (int i = 0; i < pool.size(); i++) {
            LotteryPrize source = pool.get(i), prize = new LotteryPrize();
            prize.setActivityId(row.getId()); prize.setName(source.getName().trim()); prize.setType(source.getType()); prize.setWeight(source.getWeight());
            prize.setTotal("THANKS".equals(prize.getType()) ? 0 : source.getTotal()); prize.setIssued(0); prize.setSortOrder(i);
            prize.setPoints("POINTS".equals(prize.getType()) ? source.getPoints() : 0L);
            prize.setCouponId("COUPON".equals(prize.getType()) ? source.getCouponId() : null);
            if ("GOODS".equals(prize.getType())) {
                GoodsSku sku = snapshots.get(source.getSkuId());
                prize.setSkuId(sku.getId()); prize.setGoodsName(sku.getGoodsName()); prize.setGoodsSpecs(sku.getSimpleSpecs()); prize.setGoodsImage(sku.getThumbnail());
            }
            require(prizes.insert(prize) == 1, "奖项保存失败"); saved.add(prize);
        }
        row.setPrizes(saved); return row;
    }

    /**
     * 上下架保留库存及历史；首次发布冻结规则，过期不能再次上架。
     *
     * @param id 抽奖活动ID
     * @param enabled true上架、false下架
     */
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
            if (!Boolean.TRUE.equals(row.getPublished())) require(pool.stream().allMatch(p -> validPercentage(p.getWeight())), "百分比必须为1至100的正整数");
            pool.stream().filter(p -> "COUPON".equals(p.getType())).map(LotteryPrize::getCouponId).distinct().sorted()
                .forEach(coupon -> require(validCoupon(couponLocks.lockCoupon(coupon), now(), false), "奖池优惠券已失效"));
            pool.stream().filter(p -> "GOODS".equals(p.getType())).map(LotteryPrize::getSkuId).distinct().sorted().forEach(goods::checkSku);
            row.setPublished(true);
        }
        row.setEnabled(enabled); require(activities.updateById(row) == 1, "活动状态更新失败");
    }

    /**
     * 返回今日已用及剩余次数；仅供展示，实际资格由抽奖事务再次校验。
     *
     * @param id 抽奖活动ID
     * @param member 当前登录会员ID
     * @return day北京时间日期、used已用次数、remaining剩余总次数、freeRemaining剩余免费次数、nextCostPoints下次消耗积分
     */
    @Override
    public Map<String, Object> chances(String id, String member) {
        LotteryActivity row = activities.selectById(id); require(row != null, "抽奖活动不存在");
        validateParticipation(row);
        LocalDate day = now().toInstant().atZone(ZONE).toLocalDate(); long used = used(id, member, day);
        long remaining = Math.max(0, row.getDailyLimit() - used);
        return Map.of("day", day.toString(), "used", used, "remaining", remaining,
                "freeRemaining", Math.max(0, freeLimit(row) - used), "nextCostPoints", remaining > 0 ? cost(row) : 0L);
    }

    /**
     * 执行抽奖。会员锁保护费用和每日次数，活动及奖项当前读保护库存；同请求跨天重试仍返回原结果。
     * 券不可领或奖品无库存返回谢谢参与；系统发奖错误整体回滚，不消耗次数，不留下中奖未发的记录。
     *
     * @param id 活动ID
     * @param memberId 当前会员ID
     * @param requestId 稳定请求号
     * @param expectedPoints 用户确认的本次费用，免费为0，变化时必须重新确认
     * @return 已完成结果
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public LotteryRecord draw(String id, String memberId, String requestId, long expectedPoints) {
        require(requestId != null && requestId.matches("[A-Za-z0-9-]{1,64}"), "抽奖请求号不合法");
        Member member = members.lockPointMember(memberId);
        require(member != null && Boolean.TRUE.equals(member.getDisabled()), "会员不存在或已禁用");
        LotteryRecord previous = records.findRequest(memberId, requestId);
        if (previous != null) { require(id.equals(previous.getActivityId()), "请求号已用于其他活动"); return withClaim(previous); }
        LotteryActivity row = activity(id); Date now = now();
        validateParticipation(row);
        require(Boolean.TRUE.equals(row.getEnabled()) && !now.before(row.getStartTime()) && now.before(row.getEndTime()), "活动未开始、已结束或已下架");
        LocalDate day = now.toInstant().atZone(ZONE).toLocalDate();
        long used = used(id, memberId, day);
        require(used < row.getDailyLimit(), "今日抽奖次数已用完");
        long charge = cost(row);
        require(expectedPoints == charge, "本次抽奖费用已变化，请确认后重试");
        require(member.getPoint() != null && member.getPoint() >= charge, "积分不足，无法参与本次抽奖");
        List<LotteryPrize> pool = prizes.lockPool(id);
        LotteryPrize selected = select(pool, random.nextInt(10000));
        LotteryPrize thanks = pool.stream().filter(p -> "THANKS".equals(p.getType())).findFirst().orElseThrow(() -> error("奖池配置不完整"));
        if (!"THANKS".equals(selected.getType()) && selected.getIssued() >= selected.getTotal()) selected = thanks;
        Coupon coupon = null;
        if ("COUPON".equals(selected.getType())) {
            coupon = couponLocks.lockCoupon(selected.getCouponId());
            if (!validCoupon(coupon, now, true)) selected = thanks;
            else {
                // 仅资格/发行量不足可落为未中奖，数据库及系统异常继续抛出以回滚。
                try { memberCoupons.checkCouponLimit(coupon.getId(), memberId); }
                catch (ServiceException ex) {
                    if (!Set.of(ResultCode.COUPON_RECEIVE_ERROR, ResultCode.COUPON_NUM_INSUFFICIENT_ERROR, ResultCode.COUPON_LIMIT_ERROR).contains(ex.getResultCode())) throw ex;
                    selected = thanks;
                }
            }
        }
        LotteryRecord result = new LotteryRecord();
        result.setId(SnowFlake.getIdStr());
        GoodsSku reservedSku = null;
        if ("GOODS".equals(selected.getType())) {
            reservedSku = goods.reserve(selected.getSkuId(), result.getId());
            if (reservedSku == null) selected = thanks;
        }
        result.setActivityId(id); result.setActivityName(row.getName()); result.setMemberId(memberId); result.setRequestId(requestId);
        result.setDrawDay(day); result.setPrizeId(selected.getId()); result.setPrizeName(selected.getName()); result.setPrizeType(selected.getType()); result.setPoints(selected.getPoints());
        result.setConsumedPoints(charge);
        if (charge > 0) {
            changePoints(member, charge, PointTypeEnum.REDUCE.name(), "LOTTERY_COST", "抽奖消耗：参与「" + row.getName() + "」，消耗" + charge + "积分");
            // 积分服务可能复用一级缓存对象，重新当前读余额，不能对旧对象再手动扣减。
            member = members.lockPointMember(memberId);
        }
        if ("POINTS".equals(selected.getType())) awardPoints(member, result);
        if ("COUPON".equals(selected.getType())) {
            receive.receiveCoupon(coupon.getId(), 1);
            MemberCoupon issued = new MemberCoupon(coupon); issued.setMemberId(memberId); issued.setMemberName(member.getUsername());
            // 动态券从中奖时刻生效，按北京时间包含中奖当日的N个自然日至末日23:59:59.999，避免依赖主机时区。
            if ("DYNAMICTIME".equals(coupon.getRangeDayType())) {
                issued.setStartTime(now);
                issued.setEndTime(Date.from(day.plusDays(coupon.getEffectiveDays()).atStartOfDay(ZONE).toInstant().minusMillis(1)));
            }
            issued.setPlatformFlag(true); issued.setMemberCouponStatus(MemberCouponStatusEnum.NEW.name());
            require(memberCoupons.save(issued), "优惠券发放失败"); result.setMemberCouponId(issued.getId());
        }
        if (!"THANKS".equals(selected.getType())) {
            selected.setIssued(selected.getIssued() + 1); require(prizes.updateById(selected) == 1, "奖品库存更新失败");
        }
        require(records.insert(result) == 1, "抽奖记录保存失败");
        if (reservedSku != null) createClaim(result, selected, reservedSku, member, now);
        return result;
    }

    /**
     * 按会员及活动筛选流水，买家会员ID始终来自登录上下文。
     *
     * @param page 分页参数
     * @param memberId 会员ID；买家必须传入当前登录会员ID，管理查询可为空
     * @param activityId 可选抽奖活动ID，为空时不按活动筛选
     * @return 已完成抽奖记录分页
     */
    @Override
    public IPage<LotteryRecord> records(PageVO page, String memberId, String activityId) {
        IPage<LotteryRecord> result = records.selectPage(page(page), new LambdaQueryWrapper<LotteryRecord>()
                .eq(memberId != null, LotteryRecord::getMemberId, memberId)
                .eq(activityId != null && !activityId.isBlank(), LotteryRecord::getActivityId, activityId)
                .orderByDesc(LotteryRecord::getCreateTime)
                .orderByDesc(LotteryRecord::getId));
        List<LotteryRecord> recordList = result.getRecords();
        if (recordList == null || recordList.isEmpty()) {
            return result;
        }
        List<String> goodsRecordIds = recordList.stream()
                .filter(r -> "GOODS".equals(r.getPrizeType()))
                .map(LotteryRecord::getId)
                .filter(Objects::nonNull)
                .toList();
        if (goodsRecordIds.isEmpty()) {
            return result;
        }
        List<LotteryClaim> claimList = claims.selectBatchIds(goodsRecordIds);
        Map<String, LotteryClaim> claimById = (claimList == null ? Collections.<LotteryClaim>emptyList() : claimList)
                .stream()
                .filter(Objects::nonNull)
                .collect(Collectors.toMap(LotteryClaim::getId, Function.identity(), (a, b) -> a));
        for (LotteryRecord record : recordList) {
            if ("GOODS".equals(record.getPrizeType())) {
                attachClaimView(record, claimById.get(record.getId()));
            }
        }
        return result;
    }

    /**
     * 固定万分概率选择，不按剩余库存重新归一化。
     *
     * @param pool 有序奖池
     * @param ticket 0至9999随机数
     * @return 命中奖项
     */
    static LotteryPrize select(List<LotteryPrize> pool, int ticket) {
        require(ticket >= 0 && ticket < 10000, "随机数超出范围");
        int cursor = 0;
        for (LotteryPrize prize : pool) { cursor += prize.getWeight(); if (ticket < cursor) return prize; }
        throw error("奖池概率配置不完整");
    }

    /**
     * 取统一时钟的当前时刻，资格与次数使用同一业务时刻。
     *
     * @return 当前业务时刻
     */
    private Date now() { return Date.from(clock.instant()); }

    /**
     * 构建受控分页，忽略外部动态排序。
     *
     * @param page 分页参数
     * @return 安全分页
     */
    private <T> Page<T> page(PageVO page) {
        return new Page<>(Math.max(1, Objects.requireNonNullElse(page.getPageNumber(), 1)),
                Math.max(1, Math.min(100, Objects.requireNonNullElse(page.getPageSize(), 10))));
    }

    /**
     * 锁定并校验活动存在。
     *
     * @param id 活动ID
     * @return 当前活动
     */
    private LotteryActivity activity(String id) {
        LotteryActivity row = activities.lock(id); require(row != null, "抽奖活动不存在"); return row;
    }

    /**
     * 按北京时间统计当天使用次数，未中奖同样计数。
     *
     * @param id 抽奖活动ID
     * @param member 会员ID
     * @param day 北京时间自然日
     * @return 已完成抽奖次数
     */
    private long used(String id, String member, LocalDate day) {
        Long total = records.selectCount(new LambdaQueryWrapper<LotteryRecord>().eq(LotteryRecord::getActivityId, id)
                .eq(LotteryRecord::getMemberId, member).eq(LotteryRecord::getDrawDay, day));
        return total == null ? 0L : total;
    }

    /**
     * 复用积分服务，流水描述记录本次活动、奖项及积分的业务快照；请求号由抽奖记录负责防重。
     * 持有会员行锁期间核对流水数量恰好增加一条，避免已有奖励流水掩盖本次落库失败；失败由外层事务回滚。
     *
     * @param member 已锁定会员账户
     * @param result 本次中奖结果
     */
    private void awardPoints(Member member, LotteryRecord result) {
        long points = result.getPoints();
        require(member.getPoint() != null && member.getTotalPoint() != null
            && member.getPoint() <= 9007199254740991L - points && member.getTotalPoint() <= 9007199254740991L - points, "会员积分超出支持范围");
        String content = "抽奖奖励：参与「" + result.getActivityName() + "」，获得「" + result.getPrizeName() + "」，奖励" + points + "积分";
        changePoints(member, points, PointTypeEnum.INCREASE.name(), "LOTTERY", content);
    }

    /**
     * 校验活动券归属、有效期和发行库存；领取时禁止固定券尚未生效。
     *
     * @param coupon 已锁定优惠券模板
     * @param now 当前业务时刻
     * @param issuing true发放校验、false配置校验
     * @return 是否符合活动券及当前发放约束
     */
    private boolean validCoupon(Coupon coupon, Date now, boolean issuing) {
        if (coupon == null || Boolean.TRUE.equals(coupon.getDeleteFlag()) || !"0".equals(coupon.getStoreId()) || !"ACTIVITY".equals(coupon.getGetType())) return false;
        boolean valid = "DYNAMICTIME".equals(coupon.getRangeDayType()) && coupon.getEffectiveDays() != null && coupon.getEffectiveDays() >= 1 && coupon.getEffectiveDays() <= 365
            || "FIXEDTIME".equals(coupon.getRangeDayType()) && coupon.getStartTime() != null && coupon.getEndTime() != null && coupon.getEndTime().after(now) && (!issuing || !coupon.getStartTime().after(now));
        return valid && (!issuing || coupon.getPublishNum() != null && coupon.getReceivedNum() != null && (coupon.getPublishNum() == 0 || coupon.getReceivedNum() < coupon.getPublishNum()));
    }

    /**
     * 校验新建、编辑及首次发布的百分比为正整数；存储仍使用万分点，不能通过接口绕过表单。
     *
     * @param weight 概率万分点，100万分点等于1%
     * @return 是否为1至100的整数百分比
     */
    private static boolean validPercentage(Integer weight) { return weight != null && weight >= 100 && weight <= 10000 && weight % 100 == 0; }

    /**
     * 校验必填文本长度。
     *
     * @param value 待校验文本
     * @param max 最大字符数
     * @return 是否非空且未超长
     */
    private static boolean text(String value, int max) { return value != null && !value.isBlank() && value.length() <= max; }
    /**
     * 不满足业务约束时终止并回滚。
     *
     * @param valid 是否满足业务约束
     * @param message 不满足时的业务说明
     */
    private static void require(boolean valid, String message) { if (!valid) throw error(message); }
    /**
     * 创建可展示的参数业务异常。
     *
     * @param message 可展示的业务说明
     * @return 参数业务异常
     */
    private static ServiceException error(String message) { return new ServiceException(ResultCode.PARAMS_ERROR, message); }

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
    private long freeLimit(LotteryActivity row) { return "FREE".equals(row.getParticipationMode()) ? row.getDailyLimit() : 0L; }

    /**
     * 按活动参与方式计算费用，免费模式为0，积分模式每次固定扣分。
     *
     * @param row 活动配置
     * @return 本次消耗积分，免费为0
     */
    private long cost(LotteryActivity row) { return "FREE".equals(row.getParticipationMode()) ? 0L : row.getCostPoints(); }

    /**
     * 与中奖事务共同创建14天领奖凭据，提交后才尝试发送站内信。
     *
     * @param result 本次抽奖记录
     * @param prize 命中的商品奖项
     * @param sku 已预留一件库存的规格
     * @param member 已锁定的中奖会员
     * @param current 中奖时刻
     */
    private void createClaim(LotteryRecord result, LotteryPrize prize, GoodsSku sku, Member member, Date current) {
        LotteryClaim claim = new LotteryClaim();
        claim.setId(result.getId()); claim.setMemberId(result.getMemberId());
        claim.setActivityName(result.getActivityName()); claim.setPrizeName(result.getPrizeName());
        claim.setSkuId(sku.getId()); claim.setGoodsId(sku.getGoodsId()); claim.setStoreId(sku.getStoreId());
        claim.setStoreName(sku.getStoreName()); claim.setMemberName(member.getUsername());
        claim.setSettlementPrice(sku.getPrice().setScale(2, java.math.RoundingMode.UNNECESSARY));
        claim.setGoodsName(prize.getGoodsName()); claim.setGoodsSpecs(prize.getGoodsSpecs()); claim.setGoodsImage(prize.getGoodsImage());
        claim.setStatus("PENDING_ADDRESS"); claim.setDeadline(Date.from(current.toInstant().plus(Duration.ofDays(14))));
        require(claims.insert(claim) == 1, "商品领奖记录保存失败");
        result.setClaim(claim);
        events.publishEvent(new LotteryClaimReadyEvent(claim.getId()));
    }

    /**
     * 将奖品实体裁剪为买家公开视图，隐藏库存与内部券/SKU关联字段。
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

    /**
     * 对商品结果附加同主键履约，归属由抽奖记录筛选保证，到期投影不修改持久化状态。
     *
     * @param record 已完成抽奖记录
     * @return 附带领奖状态的记录
     */
    private LotteryRecord withClaim(LotteryRecord record) {
        if ("GOODS".equals(record.getPrizeType())) {
            attachClaimView(record, claims.selectById(record.getId()));
        }
        return record;
    }

    /**
     * 基于已查询的领奖记录构建脱敏/到期投影视图并回填至抽奖记录。
     *
     * @param record 抽奖记录
     * @param row    领奖持久化记录（可为空）
     */
    private void attachClaimView(LotteryRecord record, LotteryClaim row) {
        if (row == null) {
            return;
        }
        LotteryClaim view = new LotteryClaim();
        org.springframework.beans.BeanUtils.copyProperties(row, view);
        lotteryOrders.attach(view);
        if ("PENDING_ADDRESS".equals(view.getStatus()) && !view.getDeadline().after(now())) {
            view.setStatus("EXPIRED");
        }
        record.setClaim(view);
    }

    /**
     * 复用积分服务，核对本次业务流水恰好增加一条，已有流水不能掩盖写入失败。
     *
     * @param member 已锁定的会员
     * @param points 正整数积分数量
     * @param type INCREASE增加或REDUCE减少
     * @param source 积分来源枚举值
     * @param content 可读的积分业务说明
     */
    private void changePoints(Member member, long points, String type, String source, String content) {
        var query = new LambdaQueryWrapper<MemberPointsHistory>().eq(MemberPointsHistory::getMemberId, member.getId())
                .eq(MemberPointsHistory::getPointSource, source).eq(MemberPointsHistory::getContent, content);
        long beforeCount = histories.selectCount(query);
        require(Boolean.TRUE.equals(memberService.updateMemberPoint(points, type, member.getId(), content, source)), "积分变更失败");
        require(histories.selectCount(query) == beforeCount + 1, "积分流水保存失败");
    }

}
