package cn.lili.modules.member.classification;

import cn.lili.modules.member.mapper.MemberClassificationMapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.support.TransactionTemplate;

import java.sql.Timestamp;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static cn.lili.modules.member.classification.ClassificationModels.Status;
import static cn.lili.modules.member.classification.ClassificationRules.ZONE;

/**
 * 每日交易指标计算服务，按交易号去重，现金及购物卡净额独立归集，退款只扣实际成功金额。
 * 支付统计截至上海当日零点，退款采用采集时成功状态；不伪造不存在的历史退款成功时间。
 * 四个周期一次事务发布，失败保留上一批次，不影响现有财务及结算口径。
 *
 * @author Bulbasaur
 * @since 2026-11-27
 */
@Service
@RequiredArgsConstructor
public class ClassificationMetricService {

    private static final List<Integer> PERIOD_DAYS = List.of(0, 30, 90, 365);
    private final MemberClassificationMapper db;
    private final TransactionTemplate tx;

    /**
     * 请求交易指标计算；运行中请求自动合并，daily 模式在当日已有成功批次时直接复用。
     *
     * @param daily 是否为每日定时调度触发
     * @return 指标批次主键 ID
     */
    public String enqueue(boolean daily) {
        LocalDate day = LocalDate.now(ZONE);
        Map<String, Object> active = db.one(
                "SELECT id FROM li_member_metric_batch WHERE status IN (?,?) ORDER BY id LIMIT 1",
                Status.PENDING, Status.RUNNING);
        if (active != null) {
            return active.get("id").toString();
        }
        Timestamp cutoff = Timestamp.valueOf(day.atStartOfDay());
        if (daily) {
            Map<String, Object> done = db.one(
                    "SELECT id FROM li_member_metric_batch WHERE status=? AND payment_cutoff=? ORDER BY id DESC LIMIT 1",
                    Status.SUCCESS, cutoff);
            if (done != null) {
                return done.get("id").toString();
            }
        }
        String batchId = db.id();
        db.update(
                "INSERT INTO li_member_metric_batch(id, status, payment_cutoff) VALUES (?,?,?)",
                batchId, Status.PENDING, cutoff);
        return batchId;
    }

    /**
     * 查询最近 10 条交易指标采集批次及状态。
     *
     * @return 指标批次列表
     */
    public List<Map<String, Object>> recentBatches() {
        return db.list("SELECT * FROM li_member_metric_batch ORDER BY create_time DESC, id DESC LIMIT 10");
    }

    /**
     * 判断指定交易指标批次是否已计算成功。
     *
     * @param batchId 指标批次 ID
     * @return 是否成功
     */
    public boolean isBatchSucceeded(String batchId) {
        return db.count("SELECT COUNT(*) FROM li_member_metric_batch WHERE id=? AND status=?", batchId, Status.SUCCESS) == 1;
    }

    /**
     * 处理一个待计算指标批次，累计与近 30/90/365 天四个周期在同一事务内发布，失败回滚不发布部分数据。
     */
    public void drain() {
        Map<String, Object> batch = db.one(
                "SELECT * FROM li_member_metric_batch WHERE status=? ORDER BY id LIMIT 1",
                Status.PENDING);
        if (batch == null) {
            return;
        }
        String batchId = batch.get("id").toString();
        try {
            tx.executeWithoutResult(status -> computeBatch(batchId, batch.get("payment_cutoff")));
        } catch (Exception e) {
            db.update(
                    "UPDATE li_member_metric_batch SET status=?, complete_time=NOW(), error_message=? WHERE id=?",
                    Status.FAILED, ClassificationAudienceService.message(e), batchId);
        }
    }

    /**
     * 在单事务内按四个周期归集客户有效购买次数、净成交金额与最近有效购买时间。
     *
     * @param batchId       指标批次 ID
     * @param paymentCutoff 支付统计右开截止时间（上海当日零点）
     */
    private void computeBatch(String batchId, Object paymentCutoff) {
        db.one("SELECT id FROM li_member_metric_batch WHERE id=? FOR UPDATE", batchId);
        db.update("UPDATE li_member_metric_batch SET status=? WHERE id=?", Status.RUNNING, batchId);
        LocalDate day = businessDay(paymentCutoff);
        for (int period : PERIOD_DAYS) {
            List<Object> args = new ArrayList<>(List.of(batchId, period, paymentCutoff));
            String lowerBoundClause = "";
            if (period > 0) {
                lowerBoundClause = " AND o.payment_time>=?";
                args.add(Timestamp.valueOf(day.minusDays(period).atStartOfDay()));
            }
            String sql = "INSERT INTO li_member_metric(batch_id, member_id, period_days, purchase_count, net_amount, last_purchase_time) "
                    + "SELECT ?, f.member_id, ?, COUNT(*), SUM(f.net_amount), MAX(f.payment_time) FROM ("
                    + "  SELECT o.member_id, COALESCE(NULLIF(o.trade_sn,''), o.sn) trade_key, MAX(o.payment_time) payment_time, "
                    + "  SUM(GREATEST(0, COALESCE(o.flow_price,0) + COALESCE(g.deducted,0) - COALESCE(g.refunded,0) - COALESCE(r.refunded,0))) net_amount "
                    + "  FROM li_order o "
                    + "  LEFT JOIN ("
                    + "    SELECT order_sn, "
                    + "      SUM(CASE WHEN flow_type='DECREASE' AND biz_type='ORDER_DEDUCT' THEN COALESCE(deduct_amount,0) ELSE 0 END) deducted, "
                    + "      SUM(CASE WHEN flow_type='INCREASE' AND biz_type IN ('ORDER_REFUND','ORDER_CANCEL') THEN GREATEST(COALESCE(change_amount,0),0) ELSE 0 END) refunded "
                    + "    FROM li_order_gift_card_record WHERE delete_flag=0 GROUP BY order_sn"
                    + "  ) g ON g.order_sn=o.sn "
                    + "  LEFT JOIN ("
                    + "    SELECT order_sn, SUM(total_amount) refunded FROM li_refund_log WHERE is_refund=1 GROUP BY order_sn"
                    + "  ) r ON r.order_sn=o.sn "
                    + "  WHERE o.pay_status='PAID' AND o.order_status<>'CANCELLED' AND o.payment_time<?" + lowerBoundClause
                    + "    AND COALESCE(o.order_promotion_type,'NORMAL') NOT IN ('GIFT','LOTTERY','POINTS') "
                    + "    AND NOT EXISTS (SELECT 1 FROM li_order_gift_card_record pc WHERE pc.order_sn=o.sn AND pc.biz_type='PICKUP_REDEEM' AND pc.delete_flag=0) "
                    + "  GROUP BY o.member_id, COALESCE(NULLIF(o.trade_sn,''), o.sn) HAVING net_amount>0"
                    + ") f GROUP BY f.member_id";
            db.update(sql, args.toArray());
        }
        db.update(
                "UPDATE li_member_metric_batch SET status=?, complete_time=NOW(), error_message=NULL WHERE id=?",
                Status.SUCCESS, batchId);
    }

    /**
     * 兼容不同 Connector/J 版本或格式化后的字符串，将无时区业务时间解析为上海业务日。
     *
     * @param value 数据库业务时间值
     * @return 对应上海业务日
     */
    static LocalDate businessDay(Object value) {
        if (value instanceof Timestamp timestamp) {
            return timestamp.toLocalDateTime().toLocalDate();
        }
        if (value instanceof LocalDateTime time) {
            return time.toLocalDate();
        }
        return LocalDateTime.parse(value.toString().replace(' ', 'T')).toLocalDate();
    }
}
