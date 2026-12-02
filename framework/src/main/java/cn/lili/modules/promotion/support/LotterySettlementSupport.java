package cn.lili.modules.promotion.support;

import com.alibaba.fastjson2.JSON;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.dto.StoreFlowProfitSharingDTO;
import cn.lili.modules.order.order.entity.enums.FlowTypeEnum;
import cn.lili.modules.order.order.entity.enums.OrderPromotionTypeEnum;
import cn.lili.modules.order.order.entity.enums.ProfitSharingStatusEnum;
import cn.lili.modules.order.order.mapper.StoreFlowMapper;
import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;
import org.springframework.transaction.annotation.Propagation;
import org.springframework.transaction.annotation.Transactional;
import java.math.BigDecimal;
import java.util.Date;
import java.util.Objects;

/**
 * 商品抽奖商家入账，复用商家流水和正常账期，不创建用户现金支付。
 * 中奖时锁定SKU售卖价，确认收货时由平台按此价全额承担，平台和分销佣金均为0。
 * 调用方必须持有领奖行锁，收货状态与流水同事务提交；固定主键及快照核验防止重复或错店入账。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
@Component
@RequiredArgsConstructor
public class LotterySettlementSupport {
    /** 店铺流水持久层 */
    private final StoreFlowMapper flows;

    /**
     * 商品已发货且会员确认收货时生成商家应结流水，写入失败整体回滚，正常重试不重复入账。
     * 未领取、过期或尚未发货的奖品没有结算资格；缺失中奖售价不按当前价猜测补记。
     *
     * @param claim 已锁定的商品领奖记录，调用后保存其settlementFlowId
     * @param completedAt 收货完成时刻，同时作为本期商家入账时间
     */
    @Transactional(propagation = Propagation.MANDATORY)
    public void credit(LotteryClaim claim, Date completedAt) {
        require(claim != null && "SHIPPED".equals(claim.getStatus()), "奖品尚未发货，不能结算");
        BigDecimal amount = claim.getSettlementPrice();
        require(amount != null && amount.signum() > 0 && amount.compareTo(new BigDecimal("99999999")) <= 0
                && amount.stripTrailingZeros().scale() <= 2, "奖品缺少有效的中奖售价快照，不能结算");
        require(claim.getStoreId() != null && !claim.getStoreId().isBlank() && completedAt != null, "奖品结算信息不完整");
        require(claim.getOrderSn() != null && !claim.getOrderSn().isBlank(), "奖品订单编号不存在，不能结算");
        String businessSn = claim.getOrderSn();
        String lotteryType = OrderPromotionTypeEnum.LOTTERY.name();
        String payFlowType = FlowTypeEnum.PAY.name();
        StoreFlow existing = flows.selectById(claim.getId());
        if (existing != null) {
            require(lotteryType.equals(existing.getOrderPromotionType())
                    && payFlowType.equals(existing.getFlowType())
                    && Objects.equals(claim.getStoreId(), existing.getStoreId())
                    && Objects.equals(claim.getMemberId(), existing.getMemberId())
                    && businessSn.equals(existing.getOrderSn())
                    && equalAmount(amount, existing.getBillPrice())
                    && lotteryType.equals(existing.getActivitySettlementType())
                    && equalAmount(amount, existing.getActivitySettlementPrice())
                    && equalAmount(amount, existing.getSettlementBasePrice())
                    && isZero(existing.getCommissionPrice())
                    && isZero(existing.getDistributionRebate())
                    && isZero(existing.getFinalPrice()), "奖品结算流水与中奖快照不一致，请联系管理员");
            claim.setSettlementFlowId(existing.getId());
            return;
        }
        StoreFlow flow = new StoreFlow();
        flow.setId(claim.getId());
        flow.setSn("LS" + claim.getId());
        flow.setOrderSn(businessSn);
        flow.setOrderItemSn("LI" + claim.getId());
        flow.setRefundSn("");
        flow.setFlowType(payFlowType);
        flow.setOrderPromotionType(lotteryType);
        flow.setStoreId(claim.getStoreId());
        flow.setStoreName(Objects.requireNonNullElse(claim.getStoreName(), ""));
        flow.setMemberId(claim.getMemberId());
        flow.setMemberName(Objects.requireNonNullElse(claim.getMemberName(), ""));
        flow.setGoodsId(claim.getGoodsId());
        flow.setSkuId(claim.getSkuId());
        flow.setGoodsName(Objects.requireNonNullElse(claim.getGoodsName(), claim.getPrizeName()));
        flow.setImage(claim.getGoodsImage());
        flow.setSpecs(claim.getGoodsSpecs());
        flow.setNum(1);
        flow.setFinalPrice(BigDecimal.ZERO);
        flow.setSettlementBasePrice(amount);
        flow.setActivitySettlementType(lotteryType);
        flow.setActivitySettlementPrice(amount);
        flow.setBillPrice(amount);
        flow.setCommissionPrice(BigDecimal.ZERO);
        flow.setDistributionRebate(BigDecimal.ZERO);
        flow.setSiteCouponPrice(BigDecimal.ZERO);
        flow.setSiteCouponPoint(0D);
        flow.setSiteCouponCommission(BigDecimal.ZERO);
        flow.setGiftCardSubsidyPrice(BigDecimal.ZERO);
        flow.setPaidMemberSubsidyPrice(BigDecimal.ZERO);
        flow.setPaymentName(lotteryType);
        flow.setTransactionId("");
        flow.setFullRefund(false);
        flow.setCreateTime(completedAt);
        flow.setBillTime(completedAt);
        // 不进入普通订单完结队列，不赠购物积分、不做分销结算；直接等待店铺正常出账。
        flow.setProfitSharingStatus(ProfitSharingStatusEnum.PROCESSING.name());
        StoreFlowProfitSharingDTO sharing = new StoreFlowProfitSharingDTO();
        sharing.setPrice(BigDecimal.ZERO);
        sharing.setStorePrice(amount);
        sharing.setSubsidies(amount);
        sharing.setPlatformPrice(BigDecimal.ZERO);
        sharing.setDistributionPrice(BigDecimal.ZERO);
        flow.setProfitSharing(JSON.toJSONString(sharing));
        require(flows.insert(flow) == 1, "奖品商家结算流水保存失败");
        claim.setSettlementFlowId(flow.getId());
    }

    /**
     * 比较已有流水与金额快照，不允许同一领奖ID覆盖不同金额。
     *
     * @param expected 中奖时售卖价快照，单位元
     * @param actual 已入账金额，单位元
     * @return 两者是否精确到原有金额一致
     */
    private boolean equalAmount(BigDecimal expected, BigDecimal actual) {
        return expected != null && actual != null && expected.compareTo(actual) == 0;
    }

    /**
     * 判断金额是否为零。
     *
     * @param amount 金额
     * @return 是否为零
     */
    private boolean isZero(BigDecimal amount) {
        return amount != null && amount.signum() == 0;
    }

    /**
     * 不满足入账约束时终止调用方收货事务。
     *
     * @param valid 业务约束是否满足
     * @param message 可读的失败说明
     */
    private static void require(boolean valid, String message) {
        if (!valid) throw new ServiceException(ResultCode.PARAMS_ERROR, message);
    }
}
