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
import cn.lili.modules.order.aftersale.entity.enums.ComplaintStatusEnum;
import cn.lili.modules.order.aftersale.entity.dos.AfterSale;
import cn.lili.modules.order.aftersale.mapper.AfterSaleMapper;
import cn.lili.modules.order.trade.entity.enums.AfterSaleStatusEnum;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderComplaint;
import cn.lili.modules.order.order.entity.dos.OrderComplaintCommunication;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.dto.OrderComplaintDTO;
import cn.lili.modules.order.order.entity.vo.*;
import cn.lili.modules.order.order.mapper.OrderComplaintMapper;
import cn.lili.modules.order.order.service.OrderComplaintCommunicationService;
import cn.lili.modules.order.order.service.OrderComplaintService;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import com.baomidou.mybatisplus.extension.service.impl.ServiceImpl;
import org.springframework.beans.factory.annotation.Autowired;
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
public class OrderComplaintServiceImpl extends ServiceImpl<OrderComplaintMapper, OrderComplaint> implements OrderComplaintService {

    @Autowired
    private OrderService orderService;
    @Autowired
    private OrderItemService orderItemService;
    @Autowired
    private AfterSaleMapper afterSaleMapper;
    @Autowired
    private OrderComplaintCommunicationService orderComplaintCommunicationService;

    /**
     * 分页获取交易投诉信息
     *
     * @param searchParams 查询参数
     * @param pageVO       分页参数
     * @return 交易投诉信息
     */
    @Override
    public IPage<OrderComplaint> getOrderComplainByPage(OrderComplaintSearchParams searchParams, PageVO pageVO) {
        return this.page(PageUtil.initPage(pageVO), searchParams.lambdaQueryWrapper());
    }

    /**
     * 获取交易投诉详情
     *
     * @param id 交易投诉ID
     * @return 交易投诉详情
     */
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

    /**
     * 获取交易投诉详情
     *
     * @param storeId 店铺id
     * @return 交易投诉详情
     */
    @Override
    public OrderComplaint getOrderComplainByStoreId(String storeId) {
        return this.getOne(new LambdaQueryWrapper<OrderComplaint>().eq(OrderComplaint::getStoreId, storeId));
    }

    /**
     * 为当前买家被商家拒绝或终止的售后创建投诉。
     * 先锁定售后行，再以锁定读检查未结束投诉，使多实例并发请求串行化；事务失败整体回滚。
     * 已撤销或已完成后可重新发起；不再占用订单商品投诉状态，也不修改售后状态或触发退款。
     * 商品与金额来自成交及售后快照，商品下架不影响投诉，客户端只提供售后单号和投诉内容。
     *
     * @param orderComplaintDTO 售后单号及投诉内容
     * @return 新建投诉及其发起时的售后处理快照
     */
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
        if (!baseMapper.selectList(new LambdaQueryWrapper<OrderComplaint>()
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
        this.save(complaint);
        return complaint;
    }

    /**
     * 更新交易投诉
     *
     * @param orderComplainVO 交易投诉信息
     * @return 更新结果
     */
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
        return this.updateById(orderComplainVO);
    }

    /**
     * 修改交易投诉状态
     *
     * @param operationParam 操作参数
     * @return 修改的交易投诉
     */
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
        if (!this.update(orderComplaint, new LambdaUpdateWrapper<OrderComplaint>()
                .eq(OrderComplaint::getId, orderComplaint.getId()).eq(OrderComplaint::getComplainStatus, previousStatus))) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        return orderComplaint;
    }

    @Override
    public long waitComplainNum() {
        QueryWrapper queryWrapper = Wrappers.query();
        queryWrapper.notIn("complain_status", ComplaintStatusEnum.COMPLETE.name(), ComplaintStatusEnum.CANCEL.name());
        queryWrapper.eq(CharSequenceUtil.equals(UserContext.getCurrentUser().getRole().name(), UserEnums.STORE.name()),
                "store_id", UserContext.requireCurrentStoreId());
        return this.count(queryWrapper);
    }

    @Override
    public boolean cancel(String id) {
        OrderComplaint orderComplaint = OperationalJudgment.judgment(this.getById(id));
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
        if (!this.update(lambdaUpdateWrapper)) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        return true;
    }

    @Override
    public boolean appeal(StoreAppealVO storeAppealVO) {
        //获取投诉信息
        OrderComplaint orderComplaint = OperationalJudgment.judgment(this.checkOrderComplainExist(storeAppealVO.getOrderComplaintId()));
        String previousStatus = orderComplaint.getComplainStatus();
        if (CharSequenceUtil.isNotBlank(orderComplaint.getAfterSaleSn()) && !ComplaintStatusEnum.WAIT_APPEAL.name().equals(previousStatus)) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        orderComplaint.setAppealContent(storeAppealVO.getAppealContent());
        orderComplaint.setAppealImages(storeAppealVO.getAppealImages());
        orderComplaint.setAppealTime(new Date());
        orderComplaint.setComplainStatus(ComplaintStatusEnum.WAIT_ARBITRATION.name());
        if (!this.update(orderComplaint, new LambdaUpdateWrapper<OrderComplaint>()
                .eq(OrderComplaint::getId, orderComplaint.getId()).eq(OrderComplaint::getComplainStatus, previousStatus))) {
            throw new ServiceException(ResultCode.COMPLAINT_STATUS_CHANGED);
        }
        return true;
    }

    /** 根据主键校验投诉存在，兼容无售后关联的历史投诉。 */
    private OrderComplaint checkOrderComplainExist(String id) {
        OrderComplaint orderComplaint = this.getById(id);
        if (orderComplaint == null) {
            throw new ServiceException(ResultCode.COMPLAINT_NOT_EXIT);
        }
        return orderComplaint;
    }

    /** 校验目标状态和裁决必填意见；只记录处理结果，不直接执行退款。 */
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
