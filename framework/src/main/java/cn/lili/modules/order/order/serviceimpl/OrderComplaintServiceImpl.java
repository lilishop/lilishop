package cn.lili.modules.order.order.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.OperationalJudgment;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.utils.BeanUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.entity.enums.ComplaintStatusEnum;
import cn.lili.modules.order.aftersale.mapper.AfterSaleMapper;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderComplaint;
import cn.lili.modules.order.order.entity.dos.OrderComplaintCommunication;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dto.OrderComplaintDTO;
import cn.lili.modules.order.order.entity.vo.OrderComplaintOperationParams;
import cn.lili.modules.order.order.entity.vo.OrderComplaintSearchParams;
import cn.lili.modules.order.order.entity.vo.OrderComplaintVO;
import cn.lili.modules.order.order.entity.vo.StoreAppealVO;
import cn.lili.modules.order.order.mapper.OrderComplaintMapper;
import cn.lili.modules.order.order.service.OrderComplaintCommunicationService;
import cn.lili.modules.order.order.service.OrderComplaintService;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.Date;
import java.util.List;
import java.util.Objects;

/**
 * 交易投诉业务层实现
 *
 * @author paulG
 * @since 2020/12/5
 **/
@Service
@RequiredArgsConstructor
public class OrderComplaintServiceImpl implements OrderComplaintService {

    /** 交易投诉数据访问层 */
    private final OrderComplaintMapper orderComplaintMapper;
    /** 订单服务 */
    private final OrderService orderService;
    /** 订单项服务 */
    private final OrderItemService orderItemService;
    /** 售后数据访问层 */
    private final AfterSaleMapper afterSaleMapper;
    /** 投诉通信服务 */
    private final OrderComplaintCommunicationService orderComplaintCommunicationService;

    @Override
    public boolean update(Wrapper<OrderComplaint> updateWrapper) {
        return orderComplaintMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public IPage<OrderComplaint> getOrderComplainByPage(OrderComplaintSearchParams searchParams, PageVO pageVO) {
        return orderComplaintMapper.selectPage(PageUtil.initPage(pageVO), searchParams.lambdaQueryWrapper());
    }

    @Override
    public OrderComplaintVO getOrderComplainById(String id) {
        OrderComplaint orderComplaint = this.checkOrderComplainExist(id);
        LambdaQueryWrapper<OrderComplaintCommunication> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(OrderComplaintCommunication::getComplainId, id);
        List<OrderComplaintCommunication> list = orderComplaintCommunicationService.list(queryWrapper);
        OrderComplaintVO orderComplainVO = new OrderComplaintVO(orderComplaint);
        orderComplainVO.setOrderComplaintCommunications(list);
        orderComplainVO.setOrderComplaintImages(CharSequenceUtil.isBlank(orderComplaint.getImages()) ? new String[0] : orderComplaint.getImages().split(","));
        if (orderComplaint.getAppealImages() != null) {
            orderComplainVO.setAppealImagesList(orderComplaint.getAppealImages().split(","));
        }
        return orderComplainVO;
    }

    @Override
    public OrderComplaint getOrderComplainByStoreId(String storeId) {
        return orderComplaintMapper.selectOne(new LambdaQueryWrapper<OrderComplaint>().eq(OrderComplaint::getStoreId, storeId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public OrderComplaint addOrderComplain(OrderComplaintDTO orderComplaintDTO) {
        AuthUser currentUser = Objects.requireNonNull(UserContext.getCurrentUser());
        if (CharSequenceUtil.isBlank(orderComplaintDTO.getAfterSaleSn())) {
            throw new ServiceException(ResultCode.COMPLAINT_AFTER_SALE_EMPTY);
        }
        AfterSale afterSale = afterSaleMapper.selectOne(new LambdaQueryWrapper<AfterSale>()
                .eq(AfterSale::getSn, orderComplaintDTO.getAfterSaleSn()).last("FOR UPDATE"));
        if (afterSale == null || Boolean.TRUE.equals(afterSale.getDeleteFlag())) {
            throw new ServiceException(ResultCode.COMPLAINT_AFTER_SALE_EMPTY);
        }
        if (!UserEnums.MEMBER.equals(currentUser.getRole()) || !currentUser.getId().equals(afterSale.getMemberId())) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        if (!AfterSaleStatusEnum.REFUSE.name().equals(afterSale.getServiceStatus())
                && !AfterSaleStatusEnum.SELLER_TERMINATION.name().equals(afterSale.getServiceStatus())) {
            throw new ServiceException(ResultCode.COMPLAINT_AFTER_SALE_STATUS_ERROR);
        }
        if (CharSequenceUtil.isBlank(orderComplaintDTO.getComplainTopic())
                || CharSequenceUtil.isBlank(orderComplaintDTO.getContent())
                || orderComplaintDTO.getComplainTopic().length() > 255 || orderComplaintDTO.getContent().length() > 255) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "投诉主题和内容不能为空，且各不超过255个字符");
        }
        // 锁定读保证等待售后行锁后能看到前一个事务刚提交的投诉，避免可重复读快照漏判。
        if (!orderComplaintMapper.selectList(new LambdaQueryWrapper<OrderComplaint>()
                .eq(OrderComplaint::getAfterSaleSn, afterSale.getSn())
                .eq(OrderComplaint::getDeleteFlag, false)
                .notIn(OrderComplaint::getComplainStatus, ComplaintStatusEnum.CANCEL.name(), ComplaintStatusEnum.COMPLETE.name())
                .last("FOR UPDATE")).isEmpty()) {
            throw new ServiceException(ResultCode.COMPLAINT_AFTER_SALE_DUPLICATE);
        }
        Order order = orderService.getBySn(afterSale.getOrderSn());
        OrderItem orderItem = orderItemService.getBySn(afterSale.getOrderItemSn());
        if (order == null || orderItem == null || !Objects.equals(orderItem.getOrderSn(), order.getSn())
                || !Objects.equals(order.getMemberId(), afterSale.getMemberId())
                || !Objects.equals(order.getStoreId(), afterSale.getStoreId())) {
            throw new ServiceException(ResultCode.COMPLAINT_ORDER_ITEM_EMPTY_ERROR);
        }
        OrderComplaint complaint = new OrderComplaint();
        BeanUtil.copyProperties(orderComplaintDTO, complaint);
        complaint.setImages(CharSequenceUtil.nullToEmpty(orderComplaintDTO.getImages()));
        complaint.setComplainStatus(ComplaintStatusEnum.NEW.name());
        complaint.setAfterSaleSn(afterSale.getSn());
        complaint.setOrderItemSn(afterSale.getOrderItemSn());
        complaint.setAfterSaleStatus(afterSale.getServiceStatus());
        complaint.setAfterSaleRemark(afterSale.getAuditRemark());
        complaint.setApplyRefundPrice(afterSale.getApplyRefundPrice());
        complaint.setOrderSn(afterSale.getOrderSn());
        complaint.setGoodsId(afterSale.getGoodsId());
        complaint.setSkuId(afterSale.getSkuId());
        complaint.setGoodsName(afterSale.getGoodsName());
        complaint.setGoodsImage(afterSale.getGoodsImage());
        complaint.setGoodsPrice(orderItem.getUnitPrice());
        complaint.setNum(afterSale.getNum());
        complaint.setOrderTime(order.getCreateTime());
        complaint.setOrderPrice(order.getPriceDetailDTO().getBillPrice());
        complaint.setFreightPrice(order.getPriceDetailDTO().getFreightPrice());
        complaint.setLogisticsNo(order.getLogisticsNo());
        complaint.setConsigneeMobile(order.getConsigneeMobile());
        complaint.setConsigneeAddressPath(order.getConsigneeAddressPath());
        complaint.setConsigneeName(order.getConsigneeName());
        complaint.setStoreId(afterSale.getStoreId());
        complaint.setStoreName(afterSale.getStoreName());
        complaint.setMemberId(afterSale.getMemberId());
        complaint.setMemberName(afterSale.getMemberName());
        orderComplaintMapper.insert(complaint);
        return complaint;
    }

    @Override
    public boolean updateOrderComplain(OrderComplaintVO orderComplainVO) {
        OrderComplaint existing = OperationalJudgment.judgment(this.checkOrderComplainExist(orderComplainVO.getId()));
        // 新售后投诉的关联及证据快照不可通过通用更新入口覆盖；状态统一走专用校验。
        if (CharSequenceUtil.isNotBlank(existing.getAfterSaleSn())) {
            OrderComplaintOperationParams params = new OrderComplaintOperationParams();
            params.setComplainId(existing.getId());
            params.setComplainStatus(orderComplainVO.getComplainStatus());
            params.setArbitrationResult(orderComplainVO.getArbitrationResult());
            this.updateOrderComplainByStatus(params);
            return true;
        }
        // 历史投诉不能通过通用入口伪造售后关联或快照。
        orderComplainVO.setAfterSaleSn(null);
        orderComplainVO.setOrderItemSn(null);
        orderComplainVO.setAfterSaleStatus(null);
        orderComplainVO.setAfterSaleRemark(null);
        orderComplainVO.setApplyRefundPrice(null);
        return orderComplaintMapper.updateById(orderComplainVO) > 0;
    }

    @Override
    public OrderComplaint updateOrderComplainByStatus(OrderComplaintOperationParams operationParam) {
        OrderComplaint orderComplaint = OperationalJudgment.judgment(this.checkOrderComplainExist(operationParam.getComplainId()));
        String previousStatus = orderComplaint.getComplainStatus();
        if (CharSequenceUtil.isNotBlank(orderComplaint.getAfterSaleSn())
                && (ComplaintStatusEnum.CANCEL.name().equals(previousStatus) || ComplaintStatusEnum.COMPLETE.name().equals(previousStatus)
                || ComplaintStatusEnum.NEW.name().equals(operationParam.getComplainStatus()))) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        this.checkOperationParams(operationParam, orderComplaint);
        orderComplaint.setComplainStatus(operationParam.getComplainStatus());
        // 条件更新防止并发撤销、申诉或裁决覆盖对方结果；结案只保存裁决意见，不调用售后/退款。
        if (orderComplaintMapper.update(orderComplaint, new LambdaUpdateWrapper<OrderComplaint>()
                .eq(OrderComplaint::getId, orderComplaint.getId()).eq(OrderComplaint::getComplainStatus, previousStatus)) <= 0) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        return orderComplaint;
    }

    @Override
    public long waitComplainNum() {
        LambdaQueryWrapper<OrderComplaint> queryWrapper = Wrappers.lambdaQuery();
        queryWrapper.notIn(OrderComplaint::getComplainStatus, ComplaintStatusEnum.COMPLETE.name(), ComplaintStatusEnum.CANCEL.name());
        queryWrapper.eq(CharSequenceUtil.equals(UserContext.getCurrentUser().getRole().name(), UserEnums.STORE.name()),
                OrderComplaint::getStoreId, UserContext.requireCurrentStoreId());
        Long count = orderComplaintMapper.selectCount(queryWrapper);
        return count == null ? 0L : count;
    }

    @Override
    public boolean cancel(String id) {
        OrderComplaint orderComplaint = OperationalJudgment.judgment(orderComplaintMapper.selectById(id));
        // 裁决完成不能撤销，重复撤销幂等返回；条件更新避免覆盖刚完成的裁决。
        if (orderComplaint.getComplainStatus().equals(ComplaintStatusEnum.COMPLETE.name())) {
            throw new ServiceException(ResultCode.COMPLAINT_CANCEL_ERROR);
        }
        if (ComplaintStatusEnum.CANCEL.name().equals(orderComplaint.getComplainStatus())) {
            return true;
        }
        LambdaUpdateWrapper<OrderComplaint> lambdaUpdateWrapper = Wrappers.lambdaUpdate();
        lambdaUpdateWrapper.eq(OrderComplaint::getId, id);
        lambdaUpdateWrapper.eq(OrderComplaint::getComplainStatus, orderComplaint.getComplainStatus());
        lambdaUpdateWrapper.set(OrderComplaint::getComplainStatus, ComplaintStatusEnum.CANCEL.name());
        if (orderComplaintMapper.update(null, lambdaUpdateWrapper) <= 0) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        return true;
    }

    @Override
    public boolean appeal(StoreAppealVO storeAppealVO) {
        // 获取投诉信息
        OrderComplaint orderComplaint = OperationalJudgment.judgment(this.checkOrderComplainExist(storeAppealVO.getOrderComplaintId()));
        String previousStatus = orderComplaint.getComplainStatus();
        if (CharSequenceUtil.isNotBlank(orderComplaint.getAfterSaleSn()) && !ComplaintStatusEnum.WAIT_APPEAL.name().equals(previousStatus)) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        orderComplaint.setAppealContent(storeAppealVO.getAppealContent());
        orderComplaint.setAppealImages(storeAppealVO.getAppealImages());
        orderComplaint.setAppealTime(new Date());
        orderComplaint.setComplainStatus(ComplaintStatusEnum.WAIT_ARBITRATION.name());
        if (orderComplaintMapper.update(orderComplaint, new LambdaUpdateWrapper<OrderComplaint>()
                .eq(OrderComplaint::getId, orderComplaint.getId()).eq(OrderComplaint::getComplainStatus, previousStatus)) <= 0) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        return true;
    }

    /**
     * 根据主键校验投诉存在，兼容无售后关联的历史投诉。
     *
     * @param id 投诉主键
     * @return 投诉记录
     */
    private OrderComplaint checkOrderComplainExist(String id) {
        OrderComplaint orderComplaint = orderComplaintMapper.selectById(id);
        if (orderComplaint == null) {
            throw new ServiceException(ResultCode.COMPLAINT_NOT_EXIT);
        }
        return orderComplaint;
    }

    /**
     * 校验目标状态和裁决必填意见；只记录处理结果，不直接执行退款。
     *
     * @param operationParam 操作参数
     * @param orderComplaint 投诉记录
     */
    private void checkOperationParams(OrderComplaintOperationParams operationParam, OrderComplaint orderComplaint) {
        ComplaintStatusEnum complaintStatusEnum;
        try {
            complaintStatusEnum = ComplaintStatusEnum.valueOf(operationParam.getComplainStatus());
        } catch (IllegalArgumentException | NullPointerException e) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        if (complaintStatusEnum == ComplaintStatusEnum.COMPLETE) {
            if (CharSequenceUtil.isEmpty(operationParam.getArbitrationResult())) {
                throw new ServiceException(ResultCode.COMPLAINT_ARBITRATION_RESULT_ERROR);
            }
            orderComplaint.setArbitrationResult(operationParam.getArbitrationResult());
        }
    }
}
