package cn.lili.modules.order.order.serviceimpl;

import cn.lili.modules.order.order.entity.dos.OrderPackageItem;
import cn.lili.modules.order.order.mapper.OrderPackageItemMapper;
import cn.lili.modules.order.order.service.OrderPackageItemService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 订单包裹业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 7:38 下午
 */
@Service
@Transactional(rollbackFor = Exception.class)
@RequiredArgsConstructor
public class OrderPackageItemServiceImpl implements OrderPackageItemService {

    /** 订单包裹项数据访问层 */
    private final OrderPackageItemMapper orderPackageItemMapper;

    @Override
    public boolean save(OrderPackageItem entity) {
        return orderPackageItemMapper.insert(entity) > 0;
    }

    @Override
    public List<OrderPackageItem> getOrderPackageItemListByOrderSn(String orderSn) {
        return orderPackageItemMapper.selectList(new LambdaQueryWrapper<OrderPackageItem>().eq(OrderPackageItem::getOrderSn, orderSn));
    }

    @Override
    public List<OrderPackageItem> getOrderPackageItemListByPno(String packageNo) {
        return orderPackageItemMapper.selectList(new LambdaQueryWrapper<OrderPackageItem>().eq(OrderPackageItem::getPackageNo, packageNo));
    }
}
