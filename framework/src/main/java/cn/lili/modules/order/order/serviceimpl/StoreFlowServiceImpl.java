package cn.lili.modules.order.order.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.SnowFlake;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.distribution.service.DistributionOrderService;
import cn.lili.modules.member.service.MemberOrderPointService;
import cn.lili.modules.member.util.PaidMemberRules;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.dto.StoreFlowProfitSharingDTO;
import cn.lili.modules.order.order.entity.dto.StoreFlowQueryDTO;
import cn.lili.modules.order.order.entity.enums.FlowTypeEnum;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.order.entity.enums.ProfitSharingStatusEnum;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.mapper.StoreFlowMapper;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.StoreFlowService;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.modules.payment.service.RefundLogService;
import cn.lili.modules.store.entity.dos.Bill;
import cn.lili.modules.store.entity.dto.BillSearchParams;
import cn.lili.modules.store.entity.vos.StoreFlowPayDownloadVO;
import cn.lili.modules.store.entity.vos.StoreFlowRefundDownloadVO;
import cn.lili.modules.store.support.BillQuerySupport;
import cn.lili.mybatis.util.PageUtil;
import com.alibaba.fastjson2.JSON;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Date;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * 商家订单流水业务层实现
 * 结算单读取复用独立查询组件，避免与结算单生成服务相互依赖。
 *
 * @author Chopper
 * @since 2020/11/17 7:38 下午
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class StoreFlowServiceImpl implements StoreFlowService {

    /** 商家流水数据访问层 */
    private final StoreFlowMapper storeFlowMapper;
    /** 订单数据访问层 */
    private final OrderMapper orderMapper;
    /** 子订单服务 */
    private final OrderItemService orderItemService;
    /** 退款日志服务 */
    private final RefundLogService refundLogService;
    /** 结算单查询支撑组件 */
    private final BillQuerySupport billQueries;
    /** 分销订单服务 */
    private final DistributionOrderService distributionOrderService;
    /** 会员订单积分服务 */
    private final MemberOrderPointService memberOrderPointService;

    @Override
    public long count(Wrapper<StoreFlow> queryWrapper) {
        Long count = storeFlowMapper.selectCount(queryWrapper);
        return count == null ? 0L : count;
    }

    @Override
    public IPage<StoreFlow> page(IPage<StoreFlow> page, Wrapper<StoreFlow> queryWrapper) {
        return storeFlowMapper.selectPage(page, queryWrapper);
    }

    @Override
    public void payOrder(String orderSn) {
        Order order = orderMapper.selectOne(new LambdaQueryWrapper<Order>().eq(Order::getSn, orderSn));
        if (order != null) {
            payOrder(order);
        }
    }

    @Override
    public void payOrder(Order order) {
        if (order == null) {
            return;
        }
        // 根据订单编号获取子订单列表
        List<OrderItem> orderItems = orderItemService.getByOrderSn(order.getSn());
        // 循环子订单记录流水
        for (OrderItem item : orderItems) {
            StoreFlow storeFlow = new StoreFlow(order, item, FlowTypeEnum.PAY);
            saveProfitSharing(storeFlow);
            // 添加付款交易流水
            storeFlowMapper.insert(storeFlow);
        }
    }

    @Override
    public void orderCancel(String orderSn) {
        Order order = orderMapper.selectOne(new LambdaQueryWrapper<Order>().eq(Order::getSn, orderSn));
        if (order != null) {
            orderCancel(order);
        }
    }

    @Override
    public void orderCancel(Order order) {
        if (order == null) {
            return;
        }
        // 判断订单是否是付款
        if (!PayStatusEnum.PAID.name().equals(order.getPayStatus())) {
            return;
        }
        List<OrderItem> items = orderItemService.getByOrderSn(order.getSn());

        // 修改付款记录
        storeFlowMapper.update(null, new LambdaUpdateWrapper<StoreFlow>()
                .eq(StoreFlow::getOrderSn, order.getSn())
                .set(StoreFlow::getBillTime, new Date())
                .set(StoreFlow::getProfitSharingStatus, ProfitSharingStatusEnum.ORDER_CANCEL.name())
                .set(StoreFlow::getFullRefund, true));

        // 记录退款记录
        for (OrderItem item : items) {
            StoreFlow storeFlow = new StoreFlow(order, item, FlowTypeEnum.REFUND);
            storeFlow.setProfitSharingStatus(ProfitSharingStatusEnum.ORDER_CANCEL.name());
            storeFlow.setBillTime(new Date());
            storeFlowMapper.insert(storeFlow);
        }
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void refundOrder(AfterSale afterSale) {
        // 串行锁定同一商品支付流水，防止并发售后重复回收平台补贴。
        StoreFlow payStoreFlow = storeFlowMapper.selectOne(new LambdaQueryWrapper<StoreFlow>()
                .eq(StoreFlow::getOrderItemSn, afterSale.getOrderItemSn())
                .eq(StoreFlow::getFlowType, FlowTypeEnum.PAY.name()).last("FOR UPDATE"));
        // 会员补贴按原支付流水分摊；同一售后单不能重复生成冲回流水。
        Long refundCount = storeFlowMapper.selectCount(new LambdaQueryWrapper<StoreFlow>()
                .eq(StoreFlow::getRefundSn, afterSale.getSn())
                .eq(StoreFlow::getFlowType, FlowTypeEnum.REFUND.name()));
        if (refundCount != null && refundCount > 0) {
            return;
        }
        StoreFlow storeFlow = new StoreFlow();
        // 退款
        storeFlow.setFlowType(FlowTypeEnum.REFUND.name());
        storeFlow.setSn(SnowFlake.createStr("SF"));
        storeFlow.setRefundSn(afterSale.getSn());
        storeFlow.setOrderSn(afterSale.getOrderSn());
        storeFlow.setOrderItemSn(afterSale.getOrderItemSn());
        storeFlow.setStoreId(afterSale.getStoreId());
        storeFlow.setStoreName(afterSale.getStoreName());
        storeFlow.setMemberId(afterSale.getMemberId());
        storeFlow.setMemberName(afterSale.getMemberName());
        storeFlow.setGoodsId(afterSale.getGoodsId());
        storeFlow.setGoodsName(afterSale.getGoodsName());
        storeFlow.setSkuId(afterSale.getSkuId());
        storeFlow.setImage(afterSale.getGoodsImage());
        storeFlow.setSpecs(afterSale.getSpecs());

        // 获取付款信息
        if (payStoreFlow == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "订单支付流水不存在");
        }
        if ("LOTTERY".equals(payStoreFlow.getActivitySettlementType())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "抽奖奖品不支持在线退款");
        }
        storeFlow.setOrderPromotionType(payStoreFlow.getOrderPromotionType());
        storeFlow.setActivitySettlementType(payStoreFlow.getActivitySettlementType());
        // 分类活动金额只作为原付款的冲回明细，不额外叠加到下方billPrice公式。累计数量分摊使最后一笔吸收舍入尾差。
        if (payStoreFlow.getActivitySettlementPrice() != null && payStoreFlow.getActivitySettlementPrice().signum() > 0) {
            Integer priorQuantity = storeFlowMapper.getRefundNum(payStoreFlow.getOrderItemSn());
            storeFlow.setActivitySettlementPrice(PaidMemberRules.refundSubsidy(
                    payStoreFlow.getActivitySettlementPrice(), payStoreFlow.getNum(), priorQuantity == null ? 0 : priorQuantity, afterSale.getNum()));
        }
        // 申请商品退款数量
        if (payStoreFlow.getPaidMemberSubsidyPrice() != null && payStoreFlow.getPaidMemberSubsidyPrice().signum() > 0) {
            Integer priorQuantity = storeFlowMapper.getRefundNum(payStoreFlow.getOrderItemSn());
            var subsidy = PaidMemberRules.refundSubsidy(
                    payStoreFlow.getPaidMemberSubsidyPrice(), payStoreFlow.getNum(), priorQuantity == null ? 0 : priorQuantity, afterSale.getNum());
            storeFlow.setPaidMemberSubsidyPrice(subsidy);
        }
        storeFlow.setNum(afterSale.getNum());
        // 分类ID
        storeFlow.setCategoryId(payStoreFlow.getCategoryId());
        // 沿用原支付流水的佣金来源与比例快照，确保售后退款流水对账口径一致
        storeFlow.setCommissionMode(payStoreFlow.getCommissionMode());
        storeFlow.setCommissionRate(payStoreFlow.getCommissionRate());
        // 佣金 = （佣金/订单商品数量）* 售后商品数量
        storeFlow.setCommissionPrice(calculateProportionMoney(payStoreFlow.getCommissionPrice(), payStoreFlow.getNum(), afterSale.getNum()));
        // 分销佣金 =（分销佣金/订单商品数量）* 售后商品数量
        storeFlow.setDistributionRebate(calculateProportionMoney(payStoreFlow.getDistributionRebate(), payStoreFlow.getNum(), afterSale.getNum()));
        // 流水金额 = 支付最终结算金额
        storeFlow.setFinalPrice(afterSale.getActualRefundPrice() != null ? afterSale.getActualRefundPrice() : BigDecimal.ZERO);
        // 站点优惠券补贴返还金额=(站点优惠券补贴金额/购买商品数量)*退款商品数量
        storeFlow.setSiteCouponCommission(calculateProportionMoney(payStoreFlow.getSiteCouponCommission(), payStoreFlow.getNum(), afterSale.getNum()));
        // 平台优惠券 使用金额
        storeFlow.setSiteCouponPrice(payStoreFlow.getSiteCouponPrice());
        // 站点优惠券佣金比例
        storeFlow.setSiteCouponPoint(payStoreFlow.getSiteCouponPoint());
        storeFlow.setGiftCardSubsidyPrice(calculateProportionMoney(payStoreFlow.getGiftCardSubsidyPrice(), payStoreFlow.getNum(), afterSale.getNum()));
        storeFlow.setSettlementBasePrice(calculateProportionMoney(payStoreFlow.getSettlementBasePrice(), payStoreFlow.getNum(), afterSale.getNum()));

        // 退款结算金额 = flowPrice(实际退款金额) + storeCouponCommission + paidMemberSubsidyPrice - platFormCommission - distributionCommission
        BigDecimal refundBillPrice = CurrencyUtil.addMoney(
                storeFlow.getFinalPrice(),
                storeFlow.getPaidMemberSubsidyPrice(),
                storeFlow.getSiteCouponCommission()
        ).subtract(storeFlow.getCommissionPrice() != null ? storeFlow.getCommissionPrice() : BigDecimal.ZERO)
         .subtract(storeFlow.getDistributionRebate() != null ? storeFlow.getDistributionRebate() : BigDecimal.ZERO);
        storeFlow.setBillPrice(refundBillPrice);

        // 退款日志
        RefundLog refundLog = refundLogService.queryByAfterSaleSn(afterSale.getSn());
        if (refundLog != null) {
            // 第三方流水单号
            storeFlow.setTransactionId(refundLog.getReceivableNo());
            // 支付方式
            storeFlow.setPaymentName(refundLog.getPaymentName());
        }

        // 修改付款的StoreFlow
        StoreFlowProfitSharingDTO storeFlowProfitSharingDTO = JSON.parseObject(payStoreFlow.getProfitSharing(), StoreFlowProfitSharingDTO.class);
        if (storeFlowProfitSharingDTO == null) {
            storeFlowProfitSharingDTO = new StoreFlowProfitSharingDTO();
        }
        if (storeFlow.getBillPrice() != null && payStoreFlow.getFinalPrice() != null
                && storeFlow.getBillPrice().compareTo(payStoreFlow.getFinalPrice()) == 0) {
            payStoreFlow.setFullRefund(true);
            storeFlowProfitSharingDTO.setPrice(BigDecimal.ZERO);
            storeFlowProfitSharingDTO.setStorePrice(BigDecimal.ZERO);
            storeFlowProfitSharingDTO.setPlatformPrice(BigDecimal.ZERO);
            storeFlowProfitSharingDTO.setDistributionPrice(BigDecimal.ZERO);
            storeFlowProfitSharingDTO.setSubsidies(BigDecimal.ZERO);
            payStoreFlow.setBillTime(new Date());
            payStoreFlow.setProfitSharingStatus(ProfitSharingStatusEnum.ORDER_CANCEL.name());
            // 设置退款时间
            storeFlow.setBillTime(new Date());
        } else {
            // 计算 累计订单退款金额，修改分账信息
            Integer refundNum = storeFlowMapper.getRefundNum(payStoreFlow.getOrderItemSn());
            refundNum = refundNum == null ? 0 : refundNum;
            int allNum = storeFlow.getNum() + refundNum;
            if (payStoreFlow.getNum() <= allNum) {
                payStoreFlow.setFullRefund(true);
                storeFlowProfitSharingDTO.setPrice(BigDecimal.ZERO);
                storeFlowProfitSharingDTO.setStorePrice(BigDecimal.ZERO);
                storeFlowProfitSharingDTO.setPlatformPrice(BigDecimal.ZERO);
                storeFlowProfitSharingDTO.setDistributionPrice(BigDecimal.ZERO);
                storeFlowProfitSharingDTO.setSubsidies(BigDecimal.ZERO);
                payStoreFlow.setBillTime(new Date());
                payStoreFlow.setProfitSharingStatus(ProfitSharingStatusEnum.ORDER_CANCEL.name());
                // 设置退款时间
                storeFlow.setBillTime(new Date());
            } else {
                int remainingNum = payStoreFlow.getNum() - allNum;
                storeFlowProfitSharingDTO.setPrice(calculateProportionMoney(payStoreFlow.getFinalPrice(), payStoreFlow.getNum(), remainingNum));
                storeFlowProfitSharingDTO.setStorePrice(calculateProportionMoney(payStoreFlow.getBillPrice(), payStoreFlow.getNum(), remainingNum));
                storeFlowProfitSharingDTO.setPlatformPrice(calculateProportionMoney(payStoreFlow.getCommissionPrice(), payStoreFlow.getNum(), remainingNum));
                BigDecimal totalSubsidies = CurrencyUtil.addMoney(
                        payStoreFlow.getSiteCouponCommission() != null ? payStoreFlow.getSiteCouponCommission() : BigDecimal.ZERO,
                        payStoreFlow.getGiftCardSubsidyPrice() != null ? payStoreFlow.getGiftCardSubsidyPrice() : BigDecimal.ZERO,
                        payStoreFlow.getPaidMemberSubsidyPrice());
                storeFlowProfitSharingDTO.setSubsidies(calculateProportionMoney(totalSubsidies, payStoreFlow.getNum(), remainingNum));
                storeFlowProfitSharingDTO.setDistributionPrice(calculateProportionMoney(payStoreFlow.getDistributionRebate(), payStoreFlow.getNum(), remainingNum));
            }
        }
        payStoreFlow.setProfitSharing(JSON.toJSONString(storeFlowProfitSharingDTO));
        // 修改付款流水
        storeFlowMapper.updateById(payStoreFlow);
        // 保存退款流水
        storeFlowMapper.insert(storeFlow);
    }

    @Override
    public IPage<StoreFlow> getStoreFlow(StoreFlowQueryDTO storeFlowQueryDTO) {
        return storeFlowMapper.selectPage(PageUtil.initPage(storeFlowQueryDTO.getPageVO()), generatorQueryWrapper(storeFlowQueryDTO));
    }

    @Override
    public StoreFlow queryOne(StoreFlowQueryDTO storeFlowQueryDTO) {
        return storeFlowMapper.selectOne(generatorQueryWrapper(storeFlowQueryDTO));
    }

    @Override
    public List<StoreFlowPayDownloadVO> getStoreFlowPayDownloadVO(StoreFlowQueryDTO storeFlowQueryDTO) {
        return storeFlowMapper.getStoreFlowPayDownloadVO(generatorQueryWrapper(storeFlowQueryDTO));
    }

    @Override
    public List<StoreFlowRefundDownloadVO> getStoreFlowRefundDownloadVO(StoreFlowQueryDTO storeFlowQueryDTO) {
        return storeFlowMapper.getStoreFlowRefundDownloadVO(generatorQueryWrapper(storeFlowQueryDTO));
    }

    @Override
    public IPage<StoreFlow> getStoreFlow(String id, String type, PageVO pageVO) {
        Bill bill = billQueries.getById(id);
        return this.getStoreFlow(StoreFlowQueryDTO.builder().type(type).pageVO(pageVO).bill(bill).build());
    }

    @Override
    public IPage<StoreFlow> getDistributionFlow(String id, PageVO pageVO) {
        Bill bill = billQueries.getById(id);
        return this.getStoreFlow(StoreFlowQueryDTO.builder().pageVO(pageVO).bill(bill).build());
    }

    @Override
    public List<StoreFlow> listStoreFlow(StoreFlowQueryDTO storeFlowQueryDTO) {
        return storeFlowMapper.selectList(generatorQueryWrapper(storeFlowQueryDTO));
    }

    @Override
    public void updateProfitSharingStatus() {
        // 查询待完结流水：订单已完成、全部商品项已关闭售后入口，且不存在未终结售后。
        List<StoreFlow> storeFlowList = storeFlowMapper.completeList();
        // 一笔订单可能包含多个商品项及支付、退款流水，按订单号归组，避免逐条重复结算购物积分。
        Map<String, List<StoreFlow>> orders = new LinkedHashMap<>();
        for (StoreFlow flow : storeFlowList) {
            orders.computeIfAbsent(flow.getOrderSn(), key -> new ArrayList<>()).add(flow);
        }
        for (var entry : orders.entrySet()) {
            try {
                // 先逐条完成该订单的分销结算；失败时终止本订单处理，分销服务保证重试不会重复结算。
                for (StoreFlow flow : entry.getValue()) {
                    distributionOrderService.completeOrder(flow);
                }
                // 再按最终保留金额赠送一次积分；已发放或无需赠送也视为成功。
                // 返回 false 时保留 WAIT_COMPLETE，下次任务重新核验；已完成的分销允许重复调用。
                if (!memberOrderPointService.complete(entry.getKey())) {
                    continue;
                }
                // 两项均成功后，只推进本次处理的流水 ID，避免将处理期间新增的流水一并出账。
                // WAIT_COMPLETE 转为 PROCESSING，并记录入账时间，供后续账单生成使用。
                storeFlowMapper.update(null, new LambdaUpdateWrapper<StoreFlow>()
                        .in(StoreFlow::getId, entry.getValue().stream().map(StoreFlow::getId).toList())
                        .eq(StoreFlow::getProfitSharingStatus, ProfitSharingStatusEnum.WAIT_COMPLETE.name())
                        .set(StoreFlow::getProfitSharingStatus, ProfitSharingStatusEnum.PROCESSING.name())
                        .set(StoreFlow::getBillTime, new Date()));
            } catch (Exception e) {
                // 当前订单处理失败时不推进流水，继续处理其他订单；下次任务重试，已成功赠送的积分由积分流水防重。
                log.error("订单[{}]交易完结处理失败，下次任务重试", entry.getKey(), e);
            }
        }
    }

    @Override
    public Bill getRefundBill(BillSearchParams searchParams) {
        return storeFlowMapper.getRefundBill(searchParams.queryWrapper());
    }

    @Override
    public Bill getOrderBill(BillSearchParams searchParams) {
        return storeFlowMapper.getOrderBill(searchParams.queryWrapper());
    }

    /**
     * 生成查询wrapper
     *
     * @param storeFlowQueryDTO 搜索参数
     * @return 查询wrapper
     */
    private LambdaQueryWrapper<StoreFlow> generatorQueryWrapper(StoreFlowQueryDTO storeFlowQueryDTO) {
        LambdaQueryWrapper<StoreFlow> lambdaQueryWrapper = Wrappers.lambdaQuery();
        // 分销订单过滤是否判定
        lambdaQueryWrapper.isNotNull(storeFlowQueryDTO.getJustDistribution() != null && storeFlowQueryDTO.getJustDistribution(),
                StoreFlow::getDistributionRebate);

        // 流水类型判定
        lambdaQueryWrapper.eq(CharSequenceUtil.isNotEmpty(storeFlowQueryDTO.getType()),
                StoreFlow::getFlowType, storeFlowQueryDTO.getType());

        // 售后编号判定
        lambdaQueryWrapper.eq(CharSequenceUtil.isNotEmpty(storeFlowQueryDTO.getRefundSn()),
                StoreFlow::getRefundSn, storeFlowQueryDTO.getRefundSn());

        // 订单编号判定
        lambdaQueryWrapper.eq(CharSequenceUtil.isNotEmpty(storeFlowQueryDTO.getOrderSn()),
                StoreFlow::getOrderSn, storeFlowQueryDTO.getOrderSn());

        // 订单货物编号
        lambdaQueryWrapper.eq(CharSequenceUtil.isNotEmpty(storeFlowQueryDTO.getOrderItemSn()),
                StoreFlow::getOrderItemSn, storeFlowQueryDTO.getOrderItemSn());
        // 结算单非空，则校对结算单参数
        if (storeFlowQueryDTO.getBill() != null) {
            Bill bill = storeFlowQueryDTO.getBill();
            lambdaQueryWrapper.eq(CharSequenceUtil.isNotEmpty(bill.getStoreId()), StoreFlow::getStoreId, bill.getStoreId());
            lambdaQueryWrapper.ge(bill.getStartTime() != null && bill.getEndTime() != null,
                    StoreFlow::getBillTime, bill.getStartTime());
            lambdaQueryWrapper.lt(bill.getStartTime() != null && bill.getEndTime() != null,
                    StoreFlow::getBillTime, bill.getEndTime());
        }
        return lambdaQueryWrapper;
    }

    /**
     * 添加分账内容
     *
     * @param storeFlow 店铺流水
     */
    private void saveProfitSharing(StoreFlow storeFlow) {
        StoreFlowProfitSharingDTO storeFlowProfitSharingDTO = new StoreFlowProfitSharingDTO();
        // 店铺获取
        storeFlowProfitSharingDTO.setStorePrice(storeFlow.getBillPrice());
        // 平台佣金
        storeFlowProfitSharingDTO.setPlatformPrice(storeFlow.getCommissionPrice());
        // 分销佣金
        storeFlowProfitSharingDTO.setDistributionPrice(storeFlow.getDistributionRebate());
        // 总金额
        storeFlowProfitSharingDTO.setPrice(storeFlow.getFinalPrice());
        // 平台补差（站点优惠券 + 礼品卡补贴 + 付费会员补贴）
        storeFlowProfitSharingDTO.setSubsidies(CurrencyUtil.addMoney(
                storeFlow.getSiteCouponCommission() != null ? storeFlow.getSiteCouponCommission() : BigDecimal.ZERO,
                storeFlow.getGiftCardSubsidyPrice() != null ? storeFlow.getGiftCardSubsidyPrice() : BigDecimal.ZERO,
                storeFlow.getPaidMemberSubsidyPrice()));
        // 分账详情
        storeFlow.setProfitSharing(JSON.toJSONString(storeFlowProfitSharingDTO));
        // 分账状态
        storeFlow.setProfitSharingStatus(ProfitSharingStatusEnum.WAIT_COMPLETE.name());
    }

    /**
     * 按商品数量比例分摊金额，并保留两位小数四舍五入。
     *
     * @param total     总金额，单位元
     * @param totalNum  订单购买总件数
     * @param refundNum 本次退款件数或剩余件数
     * @return 分摊后金额，单位元
     */
    private BigDecimal calculateProportionMoney(BigDecimal total, int totalNum, int refundNum) {
        if (total == null || total.signum() == 0 || totalNum <= 0 || refundNum <= 0) {
            return BigDecimal.ZERO;
        }
        return total.multiply(BigDecimal.valueOf(refundNum)).divide(BigDecimal.valueOf(totalNum), 2, RoundingMode.HALF_UP);
    }
}
