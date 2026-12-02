package cn.lili.modules.distribution.serviceimpl;

import cn.lili.common.utils.StringUtils;
import cn.lili.modules.distribution.entity.dos.DistributionOrder;
import cn.lili.modules.distribution.entity.enums.DistributionOrderStatusEnum;
import cn.lili.modules.distribution.entity.vos.DistributionOrderSearchParams;
import cn.lili.modules.distribution.mapper.DistributionOrderMapper;
import cn.lili.modules.distribution.service.DistributionOrderService;
import cn.lili.modules.distribution.service.DistributionRewardService;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 分销订单接口实现
 *
 * @author pikachu
 * @since 2020-03-14 23:04:56
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class DistributionOrderServiceImpl implements DistributionOrderService {

    /** 分销订单持久层 */
    private final DistributionOrderMapper distributionOrderMapper;

    /** 分销奖励服务 */
    private final DistributionRewardService distributionRewardService;

    @Override
    public DistributionOrder getById(String id) {
        return distributionOrderMapper.selectById(id);
    }

    @Override
    public List<DistributionOrder> list(Wrapper<DistributionOrder> queryWrapper) {
        return distributionOrderMapper.selectList(queryWrapper);
    }

    @Override
    public boolean update(Wrapper<DistributionOrder> updateWrapper) {
        return distributionOrderMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public IPage<DistributionOrder> getDistributionOrderPage(
            DistributionOrderSearchParams distributionOrderSearchParams) {
        if (StringUtils.isBlank(distributionOrderSearchParams.getSort())) {
            distributionOrderSearchParams.setSort("create_time");
        }
        return distributionOrderMapper.selectPage(PageUtil.initPage(distributionOrderSearchParams),
                distributionOrderSearchParams.queryWrapper());
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void cancelOrder(String orderSn) {
        // 释放该订单下冻结的奖励，并将分销订单标记为已退款
        distributionRewardService.cancelRewardsByOrderSn(orderSn);
        distributionOrderMapper.update(null, new LambdaUpdateWrapper<DistributionOrder>()
                .eq(DistributionOrder::getOrderSn, orderSn)
                .set(DistributionOrder::getDistributionOrderStatus, DistributionOrderStatusEnum.REFUND.name()));
    }

    @Override
    public void refundOrder(AfterSale afterSale) {
        if (afterSale == null || afterSale.getOrderItemSn() == null) {
            return;
        }
        // 按订单明细冲回已冻结/已结算的佣金
        distributionRewardService.refundRewardsByOrderItem(afterSale.getOrderItemSn());
    }

    @Override
    public void completeOrder(StoreFlow storeFlow) {
        if (storeFlow == null || storeFlow.getOrderItemSn() == null) {
            return;
        }
        String orderItemSn = storeFlow.getOrderItemSn();
        // 无分销奖励记录则无需结算
        if (!distributionRewardService.hasRewardsByOrderItemSn(orderItemSn)) {
            return;
        }
        // 结算佣金并将分销订单从未完成更新为已完成
        distributionRewardService.settleRewardsByOrderItem(orderItemSn);
        distributionOrderMapper.update(null, new LambdaUpdateWrapper<DistributionOrder>()
                .eq(DistributionOrder::getOrderItemSn, orderItemSn)
                .eq(DistributionOrder::getDistributionOrderStatus, DistributionOrderStatusEnum.NO_COMPLETED.name())
                .set(DistributionOrder::getDistributionOrderStatus, DistributionOrderStatusEnum.COMPLETE.name()));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void handlePaymentRewards(String orderSn) {
        // 委托 V2 奖励服务（写单、冻结、流水均在其内幂等完成）
        distributionRewardService.handlePaymentRewards(orderSn);
    }
}
