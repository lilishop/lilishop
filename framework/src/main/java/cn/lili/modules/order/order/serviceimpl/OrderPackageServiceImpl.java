package cn.lili.modules.order.order.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderPackage;
import cn.lili.modules.order.order.entity.dos.OrderPackageItem;
import cn.lili.modules.order.order.entity.vo.OrderPackageVO;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.mapper.OrderPackageMapper;
import cn.lili.modules.order.order.service.OrderPackageItemService;
import cn.lili.modules.order.order.service.OrderPackageService;
import cn.lili.modules.system.entity.vo.Traces;
import cn.lili.modules.system.support.LogisticsGatewaySupport;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * 订单包裹业务层实现
 * 包裹轨迹通过独立物流网关读取，不依赖会回调订单发货的完整物流服务，避免订单装配循环。
 *
 * @author Chopper
 * @since 2020/11/17 7:38 下午
 */
@Service
@Transactional(rollbackFor = Exception.class)
@RequiredArgsConstructor
public class OrderPackageServiceImpl implements OrderPackageService {

    /** 订单包裹数据访问层 */
    private final OrderPackageMapper orderPackageMapper;
    /** 订单包裹项服务 */
    private final OrderPackageItemService orderpackageItemService;
    /** 物流网关支撑 */
    private final LogisticsGatewaySupport logisticsGateway;
    /** 订单数据访问层 */
    private final OrderMapper orderMapper;

    @Override
    public boolean save(OrderPackage entity) {
        return orderPackageMapper.insert(entity) > 0;
    }

    @Override
    public List<OrderPackage> orderPackageList(String orderSn) {
        return orderPackageMapper.selectList(new LambdaQueryWrapper<OrderPackage>().eq(OrderPackage::getOrderSn, orderSn));
    }

    @Override
    public List<OrderPackageVO> getOrderPackageVOList(String orderSn) {
        AuthUser currentUser = UserContext.getCurrentUser();
        if (currentUser != null) {
            Order order = orderMapper.selectOne(new LambdaQueryWrapper<Order>()
                    .select(Order::getId, Order::getMemberId, Order::getStoreId)
                    .eq(Order::getSn, orderSn));
            if (order != null) {
                if (UserEnums.MEMBER.equals(currentUser.getRole()) && !currentUser.getId().equals(order.getMemberId())) {
                    throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
                }
                if (UserEnums.STORE.equals(currentUser.getRole()) && !currentUser.getStoreId().equals(order.getStoreId())) {
                    throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
                }
            }
        }
        List<OrderPackage> orderPackages = this.orderPackageList(orderSn);
        if (orderPackages == null || orderPackages.isEmpty()) {
            return Collections.emptyList();
        }
        List<OrderPackageVO> orderPackageVOS = new ArrayList<>();
        orderPackages.forEach(orderPackage -> {
            OrderPackageVO orderPackageVO = new OrderPackageVO(orderPackage);
            List<OrderPackageItem> orderPackageItemList = orderpackageItemService.getOrderPackageItemListByPno(orderPackage.getPackageNo());
            orderPackageVO.setOrderPackageItemList(orderPackageItemList);
            if (Boolean.TRUE.equals(orderPackageVO.getLogisticsRequired())
                    && CharSequenceUtil.isNotBlank(orderPackage.getLogisticsCode())
                    && CharSequenceUtil.isNotBlank(orderPackage.getLogisticsNo())
                    && CharSequenceUtil.isNotBlank(orderPackage.getConsigneeMobile())) {
                String mobile = orderPackage.getConsigneeMobile();
                String suffix = mobile.length() >= 4 ? mobile.substring(mobile.length() - 4) : mobile;
                Traces traces = logisticsGateway.getLogisticTrack(orderPackage.getLogisticsCode(), orderPackage.getLogisticsNo(), suffix);
                orderPackageVO.setTraces(traces);
            }
            orderPackageVOS.add(orderPackageVO);
        });

        return orderPackageVOS;
    }
}
