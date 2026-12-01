package cn.lili.modules.procurement.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.BeanUtil;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.procurement.entity.dos.ProcurementOrder;
import cn.lili.modules.procurement.entity.dos.ProcurementOrderItem;
import cn.lili.modules.procurement.entity.dto.AuditActionDTO;
import cn.lili.modules.procurement.entity.dto.ProcurementOrderCreateDTO;
import cn.lili.modules.procurement.entity.enums.ProcurementStatusEnum;
import cn.lili.modules.procurement.entity.params.ProcurementOrderSearchParams;
import cn.lili.modules.procurement.entity.vos.ProcurementOrderVO;
import cn.lili.modules.procurement.mapper.ProcurementOrderMapper;
import cn.lili.modules.procurement.service.ProcurementOrderItemService;
import cn.lili.modules.procurement.service.ProcurementOrderService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * 采购单业务实现
 * 实现采购单的创建、提交、审核、关闭、详情与分页查询
 *
 * @author Bulbasaur
 * @since 2025-12-18
 */
@Service
@RequiredArgsConstructor
public class ProcurementOrderServiceImpl implements ProcurementOrderService {

    /** 采购单数据访问层 */
    private final ProcurementOrderMapper procurementOrderMapper;
    /** 采购单明细服务 */
    private final ProcurementOrderItemService orderItemService;

    @Override
    public ProcurementOrder getById(String id) {
        return procurementOrderMapper.selectById(id);
    }

    @Override
    public boolean updateById(ProcurementOrder order) {
        return procurementOrderMapper.updateById(order) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ProcurementOrderVO create(ProcurementOrderCreateDTO dto) {
        AuthUser user = UserContext.getCurrentUser();
        if (user == null || user.getStoreId() == null) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        if (CharSequenceUtil.isEmpty(dto.getStockReasonId())) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        ProcurementOrder order = new ProcurementOrder();
        order.setOrderSn(SnowFlake.createStr("PO"));
        order.setStoreId(user.getStoreId());
        order.setStoreName(user.getStoreName());
        order.setMakerId(user.getClerkId());
        order.setMakerName(user.getUsername());
        order.setRemark(dto.getRemark());
        order.setStockReasonId(dto.getStockReasonId());
        order.setStatus(ProcurementStatusEnum.DRAFT.name());

        List<ProcurementOrderItem> items = new ArrayList<>();
        int totalQuantity = 0;
        BigDecimal totalAmount = BigDecimal.ZERO;
        for (ProcurementOrderCreateDTO.Item i : dto.getItems()) {
            ProcurementOrderItem item = new ProcurementOrderItem();
            item.setGoodsId(i.getGoodsId());
            item.setSkuId(i.getSkuId());
            item.setGoodsName(i.getGoodsName());
            item.setRetailPrice(i.getRetailPrice());
            int quantity = i.getQuantity() != null ? i.getQuantity() : 0;
            item.setQuantity(quantity);
            int taxRate = i.getTaxRate() != null ? i.getTaxRate() : 0;
            item.setTaxRate(taxRate);
            BigDecimal unitPriceWithTax = i.getUnitPriceWithTax() != null ? i.getUnitPriceWithTax() : BigDecimal.ZERO;
            item.setUnitPriceWithTax(unitPriceWithTax);
            BigDecimal taxDivisor = BigDecimal.ONE.add(BigDecimal.valueOf(taxRate).divide(BigDecimal.valueOf(100), 4, RoundingMode.HALF_UP));
            BigDecimal unitWithoutTax = CurrencyUtil.divDecimal(unitPriceWithTax, taxDivisor, 2, RoundingMode.HALF_UP);
            item.setUnitPriceWithoutTax(unitWithoutTax);
            BigDecimal qty = BigDecimal.valueOf(quantity);
            BigDecimal subtotalWithTax = CurrencyUtil.mulDecimal(unitPriceWithTax, qty).setScale(2, RoundingMode.HALF_UP);
            BigDecimal subtotalWithoutTax = CurrencyUtil.mulDecimal(unitWithoutTax, qty).setScale(2, RoundingMode.HALF_UP);
            item.setSubtotalWithTax(subtotalWithTax);
            item.setSubtotalWithoutTax(subtotalWithoutTax);
            item.setReceivedQuantity(0);
            items.add(item);
            totalQuantity += quantity;
            totalAmount = CurrencyUtil.addMoney(totalAmount, subtotalWithTax);
        }
        order.setTotalQuantity(totalQuantity);
        order.setTotalAmount(totalAmount);

        procurementOrderMapper.insert(order);
        orderItemService.saveItems(order.getId(), items);

        ProcurementOrderVO vo = new ProcurementOrderVO();
        BeanUtil.copyProperties(order, vo);
        vo.setItems(items.stream().peek(x -> x.setProcurementOrderId(order.getId())).collect(Collectors.toList()));
        return vo;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean submit(String id) {
        ProcurementOrder order = procurementOrderMapper.selectById(id);
        if (order == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        checkStoreOwner(order);
        if (!ProcurementStatusEnum.DRAFT.name().equals(order.getStatus())) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        order.setStatus(ProcurementStatusEnum.SUBMITTED.name());
        return procurementOrderMapper.updateById(order) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean audit(String id, AuditActionDTO action) {
        ProcurementOrder order = procurementOrderMapper.selectById(id);
        if (order == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        AuthUser user = checkStoreOwner(order);
        if (!ProcurementStatusEnum.SUBMITTED.name().equals(order.getStatus())) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        order.setAuditTime(new Date());
        order.setAuditorId(user.getClerkId());
        order.setAuditorName(user.getUsername());
        if (Boolean.TRUE.equals(action.getPass())) {
            order.setStatus(ProcurementStatusEnum.PENDING_INBOUND.name());
        } else {
            order.setStatus(ProcurementStatusEnum.REJECTED.name());
        }
        if (CharSequenceUtil.isNotEmpty(action.getRemark())) {
            order.setRemark(action.getRemark());
        }
        return procurementOrderMapper.updateById(order) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean close(String id) {
        ProcurementOrder order = procurementOrderMapper.selectById(id);
        if (order == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        checkStoreOwner(order);
        if (ProcurementStatusEnum.COMPLETED.name().equals(order.getStatus())
                || ProcurementStatusEnum.CLOSED.name().equals(order.getStatus())) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        order.setStatus(ProcurementStatusEnum.CLOSED.name());
        return procurementOrderMapper.updateById(order) > 0;
    }

    @Override
    public ProcurementOrderVO getDetail(String id) {
        ProcurementOrder order = procurementOrderMapper.selectById(id);
        if (order == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR);
        }
        checkStoreOwner(order);
        ProcurementOrderVO vo = new ProcurementOrderVO();
        BeanUtil.copyProperties(order, vo);
        List<ProcurementOrderItem> items = orderItemService.listByOrderId(id);
        vo.setItems(items);
        return vo;
    }

    @Override
    public IPage<ProcurementOrder> page(ProcurementOrderSearchParams params) {
        QueryWrapper<ProcurementOrder> wrapper = buildQueryWrapper(params, true);
        wrapper.orderByDesc("create_time");
        return procurementOrderMapper.selectPage(PageUtil.initPage(params), wrapper);
    }

    @Override
    public Map<String, Long> statusCount(ProcurementOrderSearchParams params) {
        QueryWrapper<ProcurementOrder> wrapper = buildQueryWrapper(params, false);
        wrapper.select("status", "COUNT(1) AS cnt");
        wrapper.groupBy("status");
        List<Map<String, Object>> rows = procurementOrderMapper.selectMaps(wrapper);
        Map<String, Long> result = new HashMap<>();
        for (Map<String, Object> row : rows) {
            Object status = row.get("status");
            Object cnt = row.get("cnt");
            if (status != null && cnt != null) {
                result.put(status.toString(), ((Number) cnt).longValue());
            }
        }
        return result;
    }

    /**
     * 校验当前登录店员对采购单的门店归属，防止跨门店越权操作
     *
     * @param order 采购单
     * @return 当前登录用户
     */
    private AuthUser checkStoreOwner(ProcurementOrder order) {
        AuthUser user = UserContext.getCurrentUser();
        if (user == null || user.getStoreId() == null) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        if (!user.getStoreId().equals(order.getStoreId())) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }
        return user;
    }

    /**
     * 构造采购单条件查询包装器
     *
     * @param params        查询参数
     * @param includeStatus 是否附加状态筛选条件
     * @return 查询包装器
     */
    private QueryWrapper<ProcurementOrder> buildQueryWrapper(ProcurementOrderSearchParams params, boolean includeStatus) {
        QueryWrapper<ProcurementOrder> wrapper = Wrappers.query();
        AuthUser user = UserContext.getCurrentUser();
        if (user != null && user.getStoreId() != null) {
            wrapper.eq("store_id", user.getStoreId());
        }
        if (CharSequenceUtil.isNotEmpty(params.getOrderSn())) {
            wrapper.eq("order_sn", params.getOrderSn());
        }
        if (includeStatus && CharSequenceUtil.isNotEmpty(params.getStatus())) {
            wrapper.eq("status", params.getStatus());
        }
        if (params.getStartCreateTime() != null) {
            wrapper.ge("create_time", params.getStartCreateTime());
        }
        if (params.getEndCreateTime() != null) {
            wrapper.le("create_time", params.getEndCreateTime());
        }
        if (params.getStartAuditTime() != null) {
            wrapper.ge("audit_time", params.getStartAuditTime());
        }
        if (params.getEndAuditTime() != null) {
            wrapper.le("audit_time", params.getEndAuditTime());
        }
        if (CharSequenceUtil.isNotEmpty(params.getGoodsName())) {
            List<String> orderIds = orderItemService.listOrderIdsByGoodsName(params.getGoodsName());
            if (!orderIds.isEmpty()) {
                wrapper.in("id", orderIds);
            } else {
                wrapper.eq("id", "0");
            }
        }
        return wrapper;
    }
}
