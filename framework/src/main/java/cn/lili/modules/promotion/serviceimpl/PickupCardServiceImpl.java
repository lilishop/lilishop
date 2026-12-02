package cn.lili.modules.promotion.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderGiftCardRecord;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.order.order.mapper.OrderGiftCardRecordMapper;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.order.service.TradeService;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.promotion.entity.dos.GiftCardCashActivity;
import cn.lili.modules.promotion.entity.dos.GiftCardCashCredential;
import cn.lili.modules.promotion.entity.dto.GiftCardCashActivityDTO;
import cn.lili.modules.promotion.entity.dto.PickupCardRedeemDTO;
import cn.lili.modules.promotion.entity.vos.PickupCardDetailVO;
import cn.lili.modules.promotion.entity.vos.PickupCardSkuVO;
import cn.lili.modules.promotion.mapper.GiftCardCashActivityMapper;
import cn.lili.modules.promotion.mapper.GiftCardCashCredentialMapper;
import cn.lili.modules.promotion.service.PickupCardRuleService;
import cn.lili.modules.promotion.service.PickupCardService;
import cn.lili.modules.promotion.support.PickupCardStockSupport;
import cn.lili.modules.promotion.support.PickupCardTradeSupport;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.List;
import java.util.Objects;

/**
 * 提货卡一次性兑换：行锁串行化同卡请求，成功核销与跨店创单同事务。
 * 商品销售价按下单时快照全额结算，免邮且不执行促销、会员价、赠品、积分或分销。
 * 交易组装、库存预扣/归还分别委托 {@link PickupCardTradeSupport} 与 {@link PickupCardStockSupport} 处理。
 *
 * @author Bulbasaur
 * @since 2026-11-05
 */
@Service
@RequiredArgsConstructor
public class PickupCardServiceImpl implements PickupCardService {

    /** 提货卡规则校验服务 */
    private final PickupCardRuleService pickupCardRuleService;

    /** 礼品卡活动持久层 */
    private final GiftCardCashActivityMapper activityMapper;

    /** 礼品卡凭证持久层 */
    private final GiftCardCashCredentialMapper credentialMapper;

    /** 交易服务 */
    private final TradeService tradeService;

    /** 订单服务 */
    private final OrderService orderService;

    /** 订单礼品卡记录持久层 */
    private final OrderGiftCardRecordMapper recordMapper;

    /** 提货卡交易组装支撑组件 */
    private final PickupCardTradeSupport tradeSupport;

    /** 提货卡库存扣减与归还支撑组件 */
    private final PickupCardStockSupport stockSupport;

    @Override
    public void validateActivity(GiftCardCashActivityDTO dto) {
        pickupCardRuleService.validateActivity(dto);
    }

    @Override
    public List<PickupCardSkuVO> goods(String skuIds) {
        return pickupCardRuleService.goods(skuIds);
    }

    @Override
    public PickupCardDetailVO detail(String memberId, String credentialId) {
        GiftCardCashCredential card = ownCard(memberId, credentialId, false);
        GiftCardCashActivity activity = activityMapper.selectById(card.getActivityId());
        if (activity == null || Boolean.TRUE.equals(activity.getDeleteFlag())) {
            throw error("提货卡活动不存在");
        }
        PickupCardDetailVO vo = new PickupCardDetailVO();
        vo.setCredentialId(card.getId());
        vo.setGiftCardName(activity.getGiftCardName());
        vo.setPickupMode(activity.getPickupMode());
        vo.setPickupCount(activity.getPickupCount());
        vo.setGoods(goods(activity.getPickupSkuIds()));
        vo.setTradeSn(card.getPickupTradeSn());
        return vo;
    }

    @Override
    public TradeDTO preview(String memberId, PickupCardRedeemDTO dto) {
        GiftCardCashCredential card = ownCard(memberId, dto.getCredentialId(), false);
        return tradeSupport.buildTrade(memberId, card, dto);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Trade redeem(String memberId, PickupCardRedeemDTO dto) {
        GiftCardCashCredential card = ownCard(memberId, dto.getCredentialId(), true);
        if (card.getPickupTradeSn() != null) {
            return tradeService.getBySn(card.getPickupTradeSn());
        }
        TradeDTO tradeDTO = tradeSupport.buildTrade(memberId, card, dto);
        stockSupport.reserveStock(tradeDTO);
        tradeSupport.renderSn(tradeDTO);
        int updated = credentialMapper.update(null, new LambdaUpdateWrapper<GiftCardCashCredential>()
                .eq(GiftCardCashCredential::getId, card.getId())
                .eq(GiftCardCashCredential::getStatus, "BOUND")
                .isNull(GiftCardCashCredential::getPickupTradeSn)
                .set(GiftCardCashCredential::getStatus, "REDEEMED")
                .set(GiftCardCashCredential::getPickupTradeSn, tradeDTO.getSn()));
        if (updated != 1) {
            throw error("提货卡已使用，请刷新查看订单");
        }
        Trade trade = tradeService.createTrade(tradeDTO);
        List<Order> orders = orderService.list(new LambdaQueryWrapper<Order>().eq(Order::getTradeSn, trade.getSn()));
        for (Order order : orders) {
            OrderGiftCardRecord record = new OrderGiftCardRecord();
            record.setId(SnowFlake.getIdStr());
            record.setOrderSn(order.getSn());
            record.setTradeSn(trade.getSn());
            record.setMemberId(memberId);
            record.setCredentialId(card.getId());
            record.setCardNo(card.getCardNo());
            record.setDeductAmount(order.getGoodsPrice().setScale(2, RoundingMode.HALF_UP));
            record.setChangeAmount(BigDecimal.ZERO);
            record.setBalanceAfter(BigDecimal.ZERO);
            record.setFlowType("DECREASE");
            record.setBizType("PICKUP_REDEEM");
            record.setBizSn(order.getSn());
            recordMapper.insert(record);
        }
        tradeService.payTrade(trade.getSn(), PaymentMethodEnum.NOT_ACTUALLY_PAID.name(), card.getId());
        trade.setPayStatus("PAID");
        return trade;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void releaseCancelledStock(OrderDetailVO detail) {
        Order order = detail.getOrder();
        if (order == null || !"CANCELLED".equals(order.getOrderStatus())) {
            return;
        }
        OrderGiftCardRecord redemption = recordMapper.selectOne(new LambdaQueryWrapper<OrderGiftCardRecord>()
                .eq(OrderGiftCardRecord::getOrderSn, order.getSn()).eq(OrderGiftCardRecord::getBizType, "PICKUP_REDEEM")
                .eq(OrderGiftCardRecord::getDeleteFlag, false).last("LIMIT 1 FOR UPDATE"));
        if (redemption == null) {
            return;
        }
        // 使用当前读，避免外层事务已建立的快照看不到上一条取消通知提交的处理记录。
        OrderGiftCardRecord cancelled = recordMapper.selectOne(new LambdaQueryWrapper<OrderGiftCardRecord>()
                .eq(OrderGiftCardRecord::getOrderSn, order.getSn()).eq(OrderGiftCardRecord::getBizType, "PICKUP_CANCEL")
                .eq(OrderGiftCardRecord::getDeleteFlag, false).last("LIMIT 1 FOR UPDATE"));
        if (cancelled != null) {
            return;
        }
        stockSupport.releaseStock(detail.getOrderItems());
        OrderGiftCardRecord marker = new OrderGiftCardRecord();
        marker.setId(SnowFlake.getIdStr());
        marker.setOrderSn(order.getSn());
        marker.setTradeSn(redemption.getTradeSn());
        marker.setMemberId(redemption.getMemberId());
        marker.setCredentialId(redemption.getCredentialId());
        marker.setCardNo(redemption.getCardNo());
        marker.setBizType("PICKUP_CANCEL");
        marker.setBizSn(order.getSn());
        marker.setFlowType("DECREASE");
        // 仅记录取消及库存已恢复；不扣款、不退款、不回卡，所有金额均为零。
        marker.setDeductAmount(BigDecimal.ZERO);
        marker.setChangeAmount(BigDecimal.ZERO);
        marker.setBalanceAfter(BigDecimal.ZERO);
        if (recordMapper.insert(marker) != 1) {
            throw error("保存提货卡取消处理记录失败，请重试");
        }
    }

    /**
     * 归属校验必须早于幂等返回，防止他人通过猜测卡 ID 获取交易。
     *
     * @param memberId 会员 ID
     * @param id       提货卡凭证 ID
     * @param lock     是否加行锁
     * @return 提货卡凭证
     */
    private GiftCardCashCredential ownCard(String memberId, String id, boolean lock) {
        LambdaQueryWrapper<GiftCardCashCredential> query = new LambdaQueryWrapper<GiftCardCashCredential>()
                .eq(GiftCardCashCredential::getId, id).eq(GiftCardCashCredential::getDeleteFlag, false);
        if (lock) {
            query.last("FOR UPDATE");
        }
        GiftCardCashCredential card = credentialMapper.selectOne(query);
        if (card == null || !Objects.equals(memberId, card.getMemberId()) || !"PICKUP".equals(card.getCardType())) {
            throw error("提货卡不存在或不属于当前会员");
        }
        return card;
    }

    /**
     * 将规则错误转换为业务异常，保持现有 API 错误响应格式。
     *
     * @param message 错误提示
     * @return 业务异常
     */
    private static ServiceException error(String message) {
        return new ServiceException(ResultCode.PARAMS_ERROR, message);
    }
}
