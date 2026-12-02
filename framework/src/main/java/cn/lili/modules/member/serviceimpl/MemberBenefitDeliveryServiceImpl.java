package cn.lili.modules.member.serviceimpl;

import cn.hutool.crypto.digest.DigestUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.*;
import cn.lili.modules.member.mapper.MemberBenefitDeliveryMapper;
import cn.lili.modules.member.mapper.MemberBenefitMapper;
import cn.lili.modules.member.mapper.MemberGradeBenefitGrantMapper;
import cn.lili.modules.member.mapper.PaidMemberOrderMapper;
import cn.lili.modules.member.service.MemberBenefitDeliveryService;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.member.util.MemberBenefitRules;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.TransactionDefinition;
import org.springframework.transaction.support.TransactionTemplate;

import java.io.Serializable;
import java.time.LocalDate;
import java.time.ZoneId;
import java.util.List;
import java.util.function.BiConsumer;

/**
 * 客户权益逐项发放服务，统一处理普通等级及付费会员的赠送积分、一次性券礼包和周期券礼包。
 * 按客户、来源类型、来源记录、权益及周期生成防重账本；每项发放独立提交，失败另开事务记录原因。
 *
 * @author Bulbasaur
 * @since 2026-11-04
 */
@Service("memberBenefitDeliveryService")
@Slf4j
@RequiredArgsConstructor
public class MemberBenefitDeliveryServiceImpl implements MemberBenefitDeliveryService {

    /** 客户权益发放账本数据访问层 */
    private final MemberBenefitDeliveryMapper memberBenefitDeliveryMapper;

    /** 客户等级权益发放记录数据访问层 */
    private final MemberGradeBenefitGrantMapper gradeGrantMapper;

    /** 客户服务 */
    private final MemberService memberService;

    /** 平台事务管理器 */
    private final PlatformTransactionManager transactionManager;

    /** 付费会员订单数据访问层 */
    private final PaidMemberOrderMapper paidOrders;

    /** 客户权益数据访问层 */
    private final MemberBenefitMapper benefits;

    @Override
    public MemberBenefitDelivery getById(Serializable id) {
        return memberBenefitDeliveryMapper.selectById(id);
    }

    @Override
    public List<MemberBenefitDelivery> list(Wrapper<MemberBenefitDelivery> queryWrapper) {
        return memberBenefitDeliveryMapper.selectList(queryWrapper);
    }

    @Override
    public void deliverGrade(String memberId, String gradeId, List<MemberBenefit> benefits,
                             BiConsumer<Member, MemberBenefit> grant) {
        // 兼容旧记录：旧等级已发放的一次性权益不会迁移后再次赠送。
        boolean first = Boolean.TRUE.equals(transaction().execute(tx -> {
            MemberGradeBenefitGrant prior = gradeGrantMapper.selectOne(new LambdaQueryWrapper<MemberGradeBenefitGrant>()
                    .eq(MemberGradeBenefitGrant::getMemberId, memberId).eq(MemberGradeBenefitGrant::getGradeId, gradeId));
            if (prior != null) return false;
            MemberGradeBenefitGrant claim = new MemberGradeBenefitGrant();
            claim.setMemberId(memberId);
            claim.setGradeId(gradeId);
            try {
                gradeGrantMapper.insert(claim);
                for (MemberBenefit benefit : benefits) {
                    if ("GIFT_POINT".equals(benefit.getBenefitType()) || ("COUPON_PACKAGE".equals(benefit.getBenefitType())
                            && "ONCE".equals(MemberBenefitRules.config(benefit.getBenefitConfig()).getStr("grantRule", "ONCE")))) {
                        memberBenefitDeliveryMapper.reserve(snapshot(memberId, gradeId, benefit, "ONCE"));
                    }
                }
                return true;
            } catch (org.springframework.dao.DuplicateKeyException e) {
                return false;
            }
        }));
        MemberGradeBenefitGrant reached = gradeGrantMapper.selectOne(new LambdaQueryWrapper<MemberGradeBenefitGrant>()
                .eq(MemberGradeBenefitGrant::getMemberId, memberId).eq(MemberGradeBenefitGrant::getGradeId, gradeId));
        if (reached == null) return;
        ZoneId zone = ZoneId.of("Asia/Shanghai");
        LocalDate since = reached.getCreateTime().toInstant().atZone(zone).toLocalDate();
        for (MemberBenefit benefit : benefits) {
            if (!"GIFT_POINT".equals(benefit.getBenefitType()) && !"COUPON_PACKAGE".equals(benefit.getBenefitType()))
                continue;
            String cycle = "GIFT_POINT".equals(benefit.getBenefitType()) ? "ONCE"
                    : MemberBenefitRules.cycle(MemberBenefitRules.config(benefit.getBenefitConfig()), since, LocalDate.now(zone));
            if (cycle == null) continue;
            MemberBenefitDelivery record = snapshot(memberId, gradeId, benefit, cycle);
            MemberBenefitDelivery previous = memberBenefitDeliveryMapper.selectById(record.getId());
            if ("ONCE".equals(cycle) && !first && previous == null) continue;
            if (previous != null && ("SUCCESS".equals(previous.getStatus()) || previous.getAttempts() >= 10)) continue;
            transaction().executeWithoutResult(tx -> memberBenefitDeliveryMapper.reserve(record));
            execute(record.getId(), grant);
        }
    }

    @Override
    public void deliverPaid(PaidMemberOrder order, List<MemberBenefit> benefits, BiConsumer<Member, MemberBenefit> grant) {
        ZoneId zone = ZoneId.of("Asia/Shanghai");
        for (MemberBenefit benefit : benefits) {
            if (!"GIFT_POINT".equals(benefit.getBenefitType()) && !"COUPON_PACKAGE".equals(benefit.getBenefitType()))
                continue;
            String cycle = "GIFT_POINT".equals(benefit.getBenefitType()) ? "ONCE" : MemberBenefitRules.cycle(
                    MemberBenefitRules.config(benefit.getBenefitConfig()), order.getStartTime().toInstant().atZone(zone).toLocalDate(), LocalDate.now(zone));
            if (cycle == null) continue;
            MemberBenefitDelivery record = snapshot(order.getMemberId(), order.getId(), benefit, cycle);
            record.setSourceType("PAID_MEMBER");
            record.setId(DigestUtil.md5Hex(order.getMemberId() + "|PAID_MEMBER|" + order.getId() + "|" + benefit.getId() + "|" + cycle));
            MemberBenefitDelivery previous = memberBenefitDeliveryMapper.selectById(record.getId());
            if (previous != null && ("SUCCESS".equals(previous.getStatus()) || previous.getAttempts() >= 10)) continue;
            transaction().executeWithoutResult(tx -> memberBenefitDeliveryMapper.reserve(record));
            execute(record.getId(), grant);
        }
    }

    @Override
    public void retry(MemberBenefitDelivery record, BiConsumer<Member, MemberBenefit> grant) {
        if (!execute(record.getId(), grant))
            throw new ServiceException(ResultCode.PARAMS_ERROR, "补发失败，请查看发放记录中的原因");
    }

    @Override
    public IPage<MemberBenefitDelivery> pageDeliveries(String memberId, String status, PageVO page) {
        LambdaQueryWrapper<MemberBenefitDelivery> query = new LambdaQueryWrapper<MemberBenefitDelivery>()
                .eq(memberId != null && !memberId.isBlank(), MemberBenefitDelivery::getMemberId, memberId)
                .eq(status != null && !status.isBlank(), MemberBenefitDelivery::getStatus, status)
                .orderByDesc(MemberBenefitDelivery::getCreateTime);
        return memberBenefitDeliveryMapper.selectPage(PageUtil.initPage(page), query);
    }

    /**
     * 创建 REQUIRES_NEW 事务模板，挂起调用方事务并独立提交或回滚。
     *
     * @return 用于预占账本、发放权益或记录失败的事务模板
     */
    private TransactionTemplate transaction() {
        TransactionTemplate tx = new TransactionTemplate(transactionManager);
        tx.setPropagationBehavior(TransactionDefinition.PROPAGATION_REQUIRES_NEW);
        return tx;
    }

    /**
     * 构造等级来源的发放快照，以客户、来源、权益和周期的摘要作为确定性主键。
     * 付费来源复用快照字段后须改写来源类型及主键，避免与等级来源混淆。
     *
     * @param memberId 领取客户ID
     * @param gradeId  来源引用，等级发放传等级ID，付费发放复用时传会员订单主键
     * @param benefit  待保存名称、类型和配置快照的权益
     * @param cycle    发放周期键，一次性权益为 ONCE，周期券由周期规则生成
     * @return 尚未持久化的发放明细
     */
    private MemberBenefitDelivery snapshot(String memberId, String gradeId, MemberBenefit benefit, String cycle) {
        MemberBenefitDelivery record = new MemberBenefitDelivery();
        record.setId(DigestUtil.md5Hex(memberId + "|GRADE|" + gradeId + "|" + benefit.getId() + "|" + cycle));
        record.setMemberId(memberId);
        record.setSourceType("GRADE");
        record.setSourceRef(gradeId);
        record.setBenefitId(benefit.getId());
        record.setBenefitName(benefit.getBenefitName());
        record.setBenefitType(benefit.getBenefitType());
        record.setBenefitConfig(benefit.getBenefitConfig());
        record.setCycleKey(cycle);
        return record;
    }

    /**
     * 锁定发放明细及客户，按权益快照执行回调，并在同一事务中保存成功状态和尝试次数。
     * 付费来源再次核验订单归属、已支付状态、左闭右开有效区间、快照关联及权益当前开启状态。
     * 回调异常时回滚发放，再独立记录失败及截取到500字符的原因；成功记录直接跳过。
     *
     * @param id    发放明细主键
     * @param grant 实际发放回调，异常将触发单项事务回滚
     * @return true 表示事务正常结束（含记录不存在或已成功而跳过），false 表示执行异常且已尝试记录失败
     */
    private boolean execute(String id, BiConsumer<Member, MemberBenefit> grant) {
        try {
            transaction().executeWithoutResult(tx -> {
                MemberBenefitDelivery record = memberBenefitDeliveryMapper.lock(id);
                if (record == null || "SUCCESS".equals(record.getStatus())) return;
                Member member = memberService.getOne(new LambdaQueryWrapper<Member>().eq(Member::getId, record.getMemberId()).last("FOR UPDATE"));
                if (member == null) throw new ServiceException(ResultCode.USER_NOT_EXIST);
                if ("PAID_MEMBER".equals(record.getSourceType())) {
                    var order = paidOrders.selectById(record.getSourceRef());
                    var currentBenefit = benefits.selectById(record.getBenefitId());
                    java.util.Date now = new java.util.Date();
                    if (order == null || !order.getMemberId().equals(record.getMemberId()) || !"PAID".equals(order.getStatus()) || order.getStartTime().after(now) || !order.getEndTime().after(now)
                            || currentBenefit == null || !"OPEN".equals(currentBenefit.getBenefitState())
                            || !cn.hutool.json.JSONUtil.toBean(order.getConfigSnapshot(), cn.lili.modules.system.entity.dto.PaidMemberSetting.class).getBenefitIds().contains(record.getBenefitId()))
                        throw new ServiceException(ResultCode.PARAMS_ERROR, "付费会员权益已失效");
                }
                MemberBenefit benefit = new MemberBenefit();
                benefit.setId(record.getBenefitId());
                benefit.setBenefitName(record.getBenefitName());
                benefit.setBenefitType(record.getBenefitType());
                benefit.setBenefitConfig(record.getBenefitConfig());
                grant.accept(member, benefit);
                record.setStatus("SUCCESS");
                record.setAttempts(record.getAttempts() + 1);
                record.setErrorMessage("");
                memberBenefitDeliveryMapper.updateById(record);
            });
            return true;
        } catch (Exception e) {
            String reason = e.getMessage() == null ? "发放失败" : e.getMessage();
            String message = reason.substring(0, Math.min(500, reason.length()));
            transaction().executeWithoutResult(tx -> memberBenefitDeliveryMapper.failed(id, message));
            log.warn("权益发放失败 recordId={}: {}", id, message);
            return false;
        }
    }
}
