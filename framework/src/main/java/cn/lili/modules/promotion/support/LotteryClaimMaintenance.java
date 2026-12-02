package cn.lili.modules.promotion.support;

import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import cn.lili.modules.promotion.entity.dto.LotteryClaimReadyEvent;
import cn.lili.modules.promotion.mapper.LotteryClaimMapper;
import cn.lili.modules.promotion.service.LotteryClaimService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;
import org.springframework.transaction.event.TransactionalEventListener;
import java.util.Date;

/**
 * 商品中奖提交后通知及后台补偿入口，单条失败隔离，领取接口自身仍严格校验14天期限。
 * 每次有界扫描，通知及过期释放由独立服务事务执行，重复调度由记录行锁和状态防重。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class LotteryClaimMaintenance {
    /** 抽奖领奖记录持久层 */
    private final LotteryClaimMapper claims;
    /** 抽奖领奖服务 */
    private final LotteryClaimService service;

    /**
     * 中奖事务提交后尝试发送消息，异常不影响已完成抽奖。
     *
     * @param event 已提交的商品领奖事件
     */
    @TransactionalEventListener
    public void afterWin(LotteryClaimReadyEvent event) { notifySafely(event.claimId()); }

    /**
     * 每分钟分批关闭到期未填地址记录，并重试仍有效的待领奖通知。
     */
    public void execute() {
        Date now = new Date();
        var overdue = claims.selectList(new LambdaQueryWrapper<LotteryClaim>().eq(LotteryClaim::getStatus, "PENDING_ADDRESS")
                .le(LotteryClaim::getDeadline, now).orderByAsc(LotteryClaim::getDeadline).last("LIMIT 100"));
        for (LotteryClaim row : overdue) {
            try { service.expire(row.getId()); }
            catch (Exception ex) { log.error("抽奖领奖过期处理失败，领奖ID={}", row.getId(), ex); }
        }
        var pending = claims.selectList(new LambdaQueryWrapper<LotteryClaim>().eq(LotteryClaim::getStatus, "PENDING_ADDRESS")
                .eq(LotteryClaim::getNoticeSent, false).gt(LotteryClaim::getDeadline, now).orderByAsc(LotteryClaim::getCreateTime).last("LIMIT 100"));
        for (LotteryClaim row : pending) notifySafely(row.getId());
    }

    /**
     * 发送异常留待下次补偿，不向中奖事务传播。
     *
     * @param id 领奖记录ID
     */
    private void notifySafely(String id) {
        try { service.notifyPending(id); }
        catch (Exception ex) { log.error("待领奖站内信发送失败，领奖ID={}", id, ex); }
    }
}
