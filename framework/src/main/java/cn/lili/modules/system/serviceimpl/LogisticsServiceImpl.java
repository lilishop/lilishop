package cn.lili.modules.system.serviceimpl;

import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.enums.SwitchEnum;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.OperationalJudgment;
import cn.lili.modules.logistics.LogisticsPluginFactory;
import cn.lili.modules.logistics.entity.dto.LabelOrderDTO;
import cn.lili.modules.logistics.entity.enums.LogisticsEnum;
import cn.lili.modules.member.service.StoreLogisticsService;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.dos.OrderItem;
import cn.lili.modules.order.order.entity.enums.DeliverStatusEnum;
import cn.lili.modules.order.order.entity.enums.OrderStatusEnum;
import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.service.OrderService;
import cn.lili.modules.store.entity.dos.StoreLogistics;
import cn.lili.modules.store.entity.dto.StoreDeliverGoodsAddressDTO;
import cn.lili.modules.store.service.StoreDetailService;
import cn.lili.modules.system.entity.dos.Logistics;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.LogisticsSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.entity.vo.Traces;
import cn.lili.modules.system.mapper.LogisticsMapper;
import cn.lili.modules.system.service.LogisticsService;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.system.support.LogisticsGatewaySupport;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.util.List;
import java.util.Map;

/**
 * 物流公司业务层实现
 * 轨迹与寄件调用复用独立网关，订单履约不反向依赖本服务，发货协作保持正常服务注入。
 *
 * @author Chopper
 * @since 2020/11/17 8:02 下午
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class LogisticsServiceImpl implements LogisticsService {

    /** 物流公司存储层 */
    private final LogisticsMapper logisticsMapper;
    /** 物流插件工厂 */
    private final LogisticsPluginFactory logisticsPluginFactory;
    /** 订单服务 */
    private final OrderService orderService;
    /** 物流网关支持组件 */
    private final LogisticsGatewaySupport logisticsGateway;
    /** 订单子项服务 */
    private final OrderItemService orderItemService;
    /** 店铺物流服务 */
    private final StoreLogisticsService storeLogisticsService;
    /** 店铺详情服务 */
    private final StoreDetailService storeDetailService;
    /** 系统设置服务 */
    private final SettingService settingService;

    @Override
    public Logistics getById(String id) {
        return logisticsMapper.selectById(id);
    }

    @Override
    public IPage<Logistics> page(IPage<Logistics> page) {
        return logisticsMapper.selectPage(page, null);
    }

    @Override
    public boolean save(Logistics logistics) {
        return logisticsMapper.insert(logistics) > 0;
    }

    @Override
    public boolean updateById(Logistics logistics) {
        return logisticsMapper.updateById(logistics) > 0;
    }

    @Override
    public boolean removeById(String id) {
        return logisticsMapper.deleteById(id) > 0;
    }

    @Override
    public Traces getLogisticTrack(String logisticsId, String logisticsNo, String phone) {
        return logisticsGateway.getLogisticTrack(logisticsId, logisticsNo, phone);
    }

    @Override
    public Traces getLogisticMapTrack(String logisticsId, String logisticsNo, String phone, String from, String to) {
        return logisticsGateway.getLogisticMapTrack(logisticsId, logisticsNo, phone, from, to);
    }

    @Override
    public Map labelOrder(String orderSn, String logisticsId) {
        //获取设置
        LogisticsSetting logisticsSetting = this.getLogisticsSetting();
        //获取订单及子订单
        Order order = null;
        if (orderService != null) {
            order = OperationalJudgment.judgment(orderService.getBySn(orderSn));
        }
        if (order == null) {
            throw new ServiceException(ResultCode.ORDER_NOT_EXIST);
        }
        if ((LogisticsEnum.SHUNFENG.name().equals(logisticsSetting.getType()) && order.getDeliverStatus().equals(DeliverStatusEnum.DELIVERED.name()) && order.getOrderStatus().equals(OrderStatusEnum.DELIVERED.name()))
                || (order.getDeliverStatus().equals(DeliverStatusEnum.UNDELIVERED.name()) && order.getOrderStatus().equals(OrderStatusEnum.UNDELIVERED.name()))) {
            //订单货物
            List<OrderItem> orderItems = orderItemService.getByOrderSn(orderSn);
            //获取对应物流
            Logistics logistics;
            if (LogisticsEnum.SHUNFENG.name().equals(logisticsSetting.getType())) {
                logistics = logisticsMapper.selectOne(new LambdaQueryWrapper<Logistics>().eq(Logistics::getCode, "SF"), false);
            } else {
                logistics = logisticsMapper.selectById(logisticsId);
            }
            // 店铺-物流公司设置
            LambdaQueryWrapper<StoreLogistics> lambdaQueryWrapper = Wrappers.lambdaQuery();
            lambdaQueryWrapper.eq(StoreLogistics::getLogisticsId, logistics.getId());
            lambdaQueryWrapper.eq(StoreLogistics::getStoreId, order.getStoreId());
            StoreLogistics storeLogistics = storeLogisticsService.getOne(lambdaQueryWrapper);
            //获取店家信息
            StoreDeliverGoodsAddressDTO storeDeliverGoodsAddressDTO = storeDetailService.getStoreDeliverGoodsAddressDto(order.getStoreId());

            LabelOrderDTO labelOrderDTO = new LabelOrderDTO();
            labelOrderDTO.setOrder(order);
            labelOrderDTO.setOrderItems(orderItems);
            labelOrderDTO.setLogistics(logistics);
            labelOrderDTO.setStoreLogistics(storeLogistics);
            labelOrderDTO.setStoreDeliverGoodsAddressDTO(storeDeliverGoodsAddressDTO);
            //触发电子面单
            Map result = logisticsPluginFactory.filePlugin().labelOrder(labelOrderDTO);
            if (result != null && result.get("logisticCode") != null && orderService != null) {
                orderService.delivery(orderSn, result.get("logisticCode").toString(), logistics.getId());
            }
            return result;
        } else {
            throw new ServiceException(ResultCode.ORDER_LABEL_ORDER_ERROR);
        }
    }

    @Override
    public String sfCreateOrder(OrderDetailVO orderDetailVO) {
        return logisticsGateway.sfCreateOrder(orderDetailVO);
    }

    @Override
    public List<Logistics> getOpenLogistics() {
        LambdaQueryWrapper<Logistics> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(Logistics::getDisabled, SwitchEnum.OPEN.name());
        return logisticsMapper.selectList(queryWrapper);
    }

    @Override
    public LogisticsSetting getLogisticsSetting() {
        Setting setting = settingService.get(SettingEnum.LOGISTICS_SETTING.name());
        return JSONUtil.toBean(setting.getSettingValue(), LogisticsSetting.class);
    }
}
