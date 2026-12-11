package cn.lili.modules.order.aftersale.serviceimpl;

import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.event.TransactionCommitSendMQEvent;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.security.OperationalJudgment;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.modules.appointment.service.AppointmentService;
import cn.lili.modules.order.aftersale.aop.AfterSaleLogPoint;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.entity.dto.AfterSaleDTO;
import cn.lili.modules.order.aftersale.entity.vo.AfterSaleApplyVO;
import cn.lili.modules.order.aftersale.entity.vo.AfterSaleNumVO;
import cn.lili.modules.order.aftersale.entity.vo.AfterSaleSearchParams;
import cn.lili.modules.order.aftersale.entity.vo.AfterSaleVO;
import cn.lili.modules.order.aftersale.mapper.AfterSaleMapper;
import cn.lili.modules.order.aftersale.service.AfterSaleService;
import cn.lili.modules.order.aftersale.support.AfterSaleOrderItemSyncSupport;
import cn.lili.modules.order.aftersale.support.AfterSaleQuerySupport;
import cn.lili.modules.order.aftersale.support.AfterSaleValidationSupport;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.trade.entity.enums.AfterSaleRefundWayEnum;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import cn.lili.modules.order.trade.entity.enums.AfterSaleTypeEnum;
import cn.lili.modules.payment.kit.RefundSupport;
import cn.lili.modules.store.entity.dto.StoreAfterSaleAddressDTO;
import cn.lili.modules.store.service.StoreDetailService;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import cn.lili.modules.system.entity.dos.Logistics;
import cn.lili.modules.system.entity.vo.Traces;
import cn.lili.modules.system.support.LogisticsGatewaySupport;
import cn.lili.mybatis.util.PageUtil;
import cn.lili.rocketmq.tags.AfterSaleTagsEnum;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.util.Date;
import java.util.List;

/**
 * 售后业务层实现
 * 物流公司及退货轨迹复用独立物流网关，不依赖包含订单发货协作的物流服务。
 *
 * @author Chopper
 * @since 2020/11/17 7:38 下午
 */
@Service
@RequiredArgsConstructor
public class AfterSaleServiceImpl implements AfterSaleService {

    /** 售后数据访问层 */
    private final AfterSaleMapper afterSaleMapper;
    /** 订单服务 */
    private final OrderService orderService;
    /** 订单项服务 */
    private final OrderItemService orderItemService;
    /** 物流网关支持组件 */
    private final LogisticsGatewaySupport logisticsGateway;
    /** 店铺详情服务 */
    private final StoreDetailService storeDetailService;
    /** 退款支撑组件 */
    private final RefundSupport refundSupport;
    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;
    /** 应用事件发布器 */
    private final ApplicationEventPublisher applicationEventPublisher;
    /** 预约服务 */
    private final AppointmentService appointmentService;
    /** 售后查询支撑组件 */
    private final AfterSaleQuerySupport afterSaleQuerySupport;
    /** 售后校验支撑组件 */
    private final AfterSaleValidationSupport afterSaleValidationSupport;
    /** 售后订单项同步支撑组件 */
    private final AfterSaleOrderItemSyncSupport afterSaleOrderItemSyncSupport;

    @Override
    public IPage<AfterSaleVO> getAfterSalePages(AfterSaleSearchParams saleSearchParams) {
        return afterSaleMapper.queryByParams(PageUtil.initPage(saleSearchParams), saleSearchParams.queryWrapper());
    }

    @Override
    public AfterSaleNumVO getAfterSaleNumVO(AfterSaleSearchParams saleSearchParams) {
        return afterSaleQuerySupport.getAfterSaleNumVO(this.afterSaleMapper, saleSearchParams);
    }

    @Override
    public List<AfterSale> exportAfterSaleOrder(AfterSaleSearchParams saleSearchParams) {
        return afterSaleMapper.selectList(saleSearchParams.queryWrapper());
    }

    @Override
    public AfterSaleVO getAfterSale(String sn) {
        return this.afterSaleMapper.getAfterSaleVO(sn);
    }

    @Override
    public AfterSaleApplyVO getAfterSaleVO(String sn) {
        OrderItem orderItem = orderItemService.getBySn(sn);
        Order order = OperationalJudgment.judgment(orderService.getBySn(orderItem.getOrderSn()));
        return afterSaleQuerySupport.buildAfterSaleApplyVO(
                orderItem, order, appointmentService, afterSaleValidationSupport);
    }

    @Override
    @AfterSaleLogPoint(sn = "#rvt.sn", description = "'售后申请:售后编号['+#rvt.sn+']'")
    @SystemLogPoint(description = "售后-售后申请", customerLog = "'售后申请:售后编号['+#rvt.sn+']'")
    @Transactional(rollbackFor = Exception.class)
    public AfterSale saveAfterSale(AfterSaleDTO afterSaleDTO) {
        // 过滤售后原因敏感词
        afterSaleDTO.setReason(SensitiveWordsHelper.filter(SensitiveFilterScene.REASON, afterSaleDTO.getReason()));
        // 检查当前订单是否可申请售后
        afterSaleValidationSupport.checkAfterSaleType(this.afterSaleMapper, afterSaleDTO);

        // 构建并保存售后
        AfterSale afterSale = afterSaleValidationSupport.buildNewAfterSale(this.afterSaleMapper, afterSaleDTO);
        afterSaleMapper.insert(afterSale);
        this.sendAfterSaleMessage(afterSale);
        afterSaleOrderItemSyncSupport.updateOrderItemAfterSaleStatus(afterSale);
        return afterSale;
    }

    @AfterSaleLogPoint(sn = "#afterSaleSn", description = "'审核售后:售后编号['+#afterSaleSn+']' ", serviceStatus = "#serviceStatus")
    @SystemLogPoint(description = "售后-审核售后", customerLog = "'审核售后:售后编号['+#afterSaleSn+']，'+ #serviceStatus")
    @Transactional(rollbackFor = Exception.class)
    @Override
    public AfterSale review(String afterSaleSn, String serviceStatus, String remark, BigDecimal actualRefundPrice) {
        AfterSale afterSale = OperationalJudgment.judgment(this.getBySn(afterSaleSn));
        if (!afterSale.getServiceStatus().equals(AfterSaleStatusEnum.APPLY.name())) {
            throw new ServiceException(ResultCode.AFTER_SALES_DOUBLE_ERROR);
        }
        AfterSaleStatusEnum afterSaleStatusEnum;
        if (serviceStatus.equals(AfterSaleStatusEnum.PASS.name())) {
            afterSaleValidationSupport.validateReviewRefundPrice(this.afterSaleMapper, afterSale, actualRefundPrice);
            afterSale.setActualRefundPrice(actualRefundPrice);
            if (afterSale.getServiceType().equals(AfterSaleTypeEnum.RETURN_MONEY.name())) {
                if (afterSale.getRefundWay().equals(AfterSaleRefundWayEnum.ORIGINAL.name())) {
                    refundSupport.refund(afterSale);
                    afterSale.setRefundTime(new Date());
                    afterSaleStatusEnum = AfterSaleStatusEnum.COMPLETE;
                } else {
                    afterSaleStatusEnum = AfterSaleStatusEnum.WAIT_REFUND;
                }
            } else {
                afterSaleStatusEnum = AfterSaleStatusEnum.PASS;
            }
        } else {
            afterSale.setActualRefundPrice(actualRefundPrice != null ? actualRefundPrice : BigDecimal.ZERO);
            afterSaleStatusEnum = AfterSaleStatusEnum.REFUSE;
        }
        afterSale.setServiceStatus(afterSaleStatusEnum.name());
        afterSale.setAuditRemark(remark);

        this.updateAfterSale(afterSaleSn, afterSale);
        afterSaleOrderItemSyncSupport.updateOrderItemAfterSaleStatus(afterSale);
        this.sendAfterSaleMessage(afterSale);
        afterSaleOrderItemSyncSupport.notifyAppointmentRefundIfNeeded(afterSale);
        return afterSale;
    }

    @AfterSaleLogPoint(sn = "#afterSaleSn", description = "'买家退货,物流填写:单号['+#afterSaleSn+']，物流单号为['+#logisticsNo+']'")
    @SystemLogPoint(description = "售后-买家退货,物流填写", customerLog = "'买家退货,物流填写:单号['+#afterSaleSn+']，物流单号为['+#logisticsNo+']'")
    @Override
    public AfterSale buyerDelivery(String afterSaleSn, String logisticsNo, String logisticsId, Date mDeliverTime) {
        AfterSale afterSale = OperationalJudgment.judgment(this.getBySn(afterSaleSn));
        if (!afterSale.getServiceStatus().equals(AfterSaleStatusEnum.PASS.name())) {
            throw new ServiceException(ResultCode.AFTER_STATUS_ERROR);
        }
        Logistics logistics = logisticsGateway.getById(logisticsId);
        if (logistics == null) {
            throw new ServiceException(ResultCode.AFTER_STATUS_ERROR);
        }

        afterSale.setMLogisticsCode(logistics.getId());
        afterSale.setMLogisticsName(logistics.getName());
        afterSale.setMLogisticsNo(logisticsNo);
        afterSale.setMDeliverTime(mDeliverTime);
        afterSale.setServiceStatus(AfterSaleStatusEnum.BUYER_RETURN.name());

        this.updateAfterSale(afterSaleSn, afterSale);
        return afterSale;
    }

    @Override
    public Traces deliveryTraces(String afterSaleSn) {
        AfterSale afterSale = OperationalJudgment.judgment(this.getBySn(afterSaleSn));
        return logisticsGateway.getLogisticTrack(afterSale.getMLogisticsCode(), afterSale.getMLogisticsNo(),
                storeDetailService.getStoreDetail(afterSale.getStoreId()).getSalesConsigneeMobile());
    }

    @Override
    @AfterSaleLogPoint(sn = "#afterSaleSn", description = "#serviceStatus.equals('PASS')?" +
            "'售后-商家收货:单号['+#afterSaleSn+'],处理结果[商家收货]':'售后-商家收货:单号['+#afterSaleSn+'],处理结果[商家拒收],原因['+#remark+']'")
    @SystemLogPoint(description = "售后-商家收货", customerLog = "#serviceStatus.equals('PASS')?" +
            "'售后-商家收货:单号['+#afterSaleSn+'],处理结果[商家收货]':'售后-商家收货:单号['+#afterSaleSn+'],处理结果[商家拒收],原因['+#remark+']'")
    @Transactional(rollbackFor = Exception.class)
    public AfterSale storeConfirm(String afterSaleSn, String serviceStatus, String remark) {
        AfterSale afterSale = OperationalJudgment.judgment(this.getBySn(afterSaleSn));
        if (!afterSale.getServiceStatus().equals(AfterSaleStatusEnum.BUYER_RETURN.name())) {
            throw new ServiceException(ResultCode.AFTER_STATUS_ERROR);
        }
        AfterSaleStatusEnum afterSaleStatusEnum;
        String pass = AfterSaleStatusEnum.PASS.name();
        if (pass.equals(serviceStatus) && afterSale.getRefundWay().equals(AfterSaleRefundWayEnum.ORIGINAL.name())) {
            refundSupport.refund(afterSale);
            afterSale.setRefundTime(new Date());
            afterSaleStatusEnum = AfterSaleStatusEnum.COMPLETE;
        } else if (pass.equals(serviceStatus)) {
            afterSaleStatusEnum = AfterSaleStatusEnum.WAIT_REFUND;
        } else {
            afterSaleStatusEnum = AfterSaleStatusEnum.SELLER_TERMINATION;
        }
        afterSale.setServiceStatus(afterSaleStatusEnum.name());
        afterSale.setAuditRemark(remark);

        this.updateAfterSale(afterSaleSn, afterSale);
        afterSaleOrderItemSyncSupport.updateOrderItemAfterSaleStatus(afterSale);
        this.sendAfterSaleMessage(afterSale);
        afterSaleOrderItemSyncSupport.notifyAppointmentRefundIfNeeded(afterSale);
        return afterSale;
    }

    @Override
    @AfterSaleLogPoint(sn = "#afterSaleSn", description = "'售后-平台退款:单号['+#afterSaleSn+']，备注为['+#remark+']'")
    @SystemLogPoint(description = "售后-平台退款", customerLog = "'售后-平台退款:单号['+#afterSaleSn+']，备注为['+#remark+']'")
    @Transactional(rollbackFor = Exception.class)
    public AfterSale refund(String afterSaleSn, String remark) {
        AfterSale afterSale = OperationalJudgment.judgment(afterSaleMapper.selectOne(new LambdaQueryWrapper<AfterSale>()
                .eq(AfterSale::getSn, afterSaleSn).last("FOR UPDATE")));
        if (!AfterSaleStatusEnum.WAIT_REFUND.name().equals(afterSale.getServiceStatus())) {
            throw new ServiceException(ResultCode.AFTER_STATUS_ERROR);
        }
        refundSupport.refund(afterSale);
        afterSale.setRefundTime(new Date());
        afterSale.setServiceStatus(AfterSaleStatusEnum.COMPLETE.name());
        this.updateAfterSale(afterSaleSn, afterSale);
        this.sendAfterSaleMessage(afterSale);
        afterSaleOrderItemSyncSupport.notifyAppointmentRefundIfNeeded(afterSale);
        return afterSale;
    }

    @Override
    @AfterSaleLogPoint(sn = "#afterSaleSn", description = "'售后-买家确认解决:单号['+#afterSaleSn+']'")
    @SystemLogPoint(description = "售后-买家确认解决", customerLog = "'售后-买家确认解决:单号['+#afterSaleSn+']'")
    public AfterSale complete(String afterSaleSn) {
        AfterSale afterSale = this.getBySn(afterSaleSn);
        afterSale.setServiceStatus(AfterSaleStatusEnum.COMPLETE.name());
        this.updateAfterSale(afterSaleSn, afterSale);
        return afterSale;
    }

    @Override
    @AfterSaleLogPoint(sn = "#afterSaleSn", description = "'售后-买家取消:单号['+#afterSaleSn+']'")
    @SystemLogPoint(description = "售后-取消售后", customerLog = "'售后-买家取消:单号['+#afterSaleSn+']'")
    @Transactional(rollbackFor = Exception.class)
    public AfterSale cancel(String afterSaleSn) {
        AfterSale afterSale = OperationalJudgment.judgment(this.getBySn(afterSaleSn));
        if (afterSale.getServiceStatus().equals(AfterSaleStatusEnum.APPLY.name())
                || afterSale.getServiceStatus().equals(AfterSaleStatusEnum.PASS.name())) {
            afterSale.setServiceStatus(AfterSaleStatusEnum.BUYER_CANCEL.name());
            this.updateAfterSale(afterSaleSn, afterSale);
            afterSaleOrderItemSyncSupport.updateOrderItemAfterSaleStatus(afterSale);
            return afterSale;
        }
        throw new ServiceException(ResultCode.AFTER_SALES_CANCEL_ERROR);
    }

    @Override
    public StoreAfterSaleAddressDTO getStoreAfterSaleAddressDTO(String sn) {
        return storeDetailService.getStoreAfterSaleAddressDTO(OperationalJudgment.judgment(this.getBySn(sn)).getStoreId());
    }

    /**
     * 发送售后消息
     *
     * @param afterSale 售后对象
     */
    @Transactional(rollbackFor = Exception.class)
    public void sendAfterSaleMessage(AfterSale afterSale) {
        applicationEventPublisher.publishEvent(new TransactionCommitSendMQEvent("发送售后单状态变更MQ消息", messageTopicProperties.getAfterSaleTopic(),
                AfterSaleTagsEnum.AFTER_SALE_STATUS_CHANGE.name(), JSONUtil.toJsonStr(afterSale)));
    }

    /**
     * 根据售后单号查询售后记录
     *
     * @param sn 售后单号
     * @return 售后实体
     */
    private AfterSale getBySn(String sn) {
        return afterSaleMapper.selectOne(Wrappers.<AfterSale>lambdaQuery().eq(AfterSale::getSn, sn));
    }

    /**
     * 按售后单号更新售后记录
     *
     * @param afterSaleSn 售后单号
     * @param afterSale   售后实体
     */
    private void updateAfterSale(String afterSaleSn, AfterSale afterSale) {
        LambdaUpdateWrapper<AfterSale> queryWrapper = Wrappers.lambdaUpdate();
        queryWrapper.eq(AfterSale::getSn, afterSaleSn);
        afterSaleMapper.update(afterSale, queryWrapper);
    }
}
