package cn.lili.modules.order.trade.serviceimpl;

import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.order.trade.entity.dos.OrderLog;
import cn.lili.modules.order.trade.mapper.OrderLogMapper;
import cn.lili.modules.order.trade.service.OrderLogService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.Collection;
import java.util.List;

/**
 * 订单日志业务层实现
 *
 * @author Chopper
 * @since 2020-02-25 14:10:16
 */
@Service
@RequiredArgsConstructor
public class OrderLogServiceImpl implements OrderLogService {

    /** 订单日志数据访问层 */
    private final OrderLogMapper orderLogMapper;

    @Override
    public OrderLog getById(String id) {
        return orderLogMapper.selectById(id);
    }

    @Override
    public boolean save(OrderLog entity) {
        return orderLogMapper.insert(entity) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveBatch(Collection<OrderLog> entities) {
        if (entities == null || entities.isEmpty()) {
            return true;
        }
        for (OrderLog entity : entities) {
            orderLogMapper.insert(entity);
        }
        return true;
    }

    @Override
    public List<OrderLog> getOrderLog(String orderSn) {
        LambdaQueryWrapper<OrderLog> lambdaQueryWrapper = Wrappers.lambdaQuery();
        lambdaQueryWrapper.eq(OrderLog::getOrderSn, orderSn);
        return orderLogMapper.selectList(lambdaQueryWrapper);
    }

    @Override
    public IPage<OrderLog> getByPage(OrderLog entity, SearchVO searchVO, PageVO pageVO) {
        return orderLogMapper.selectPage(PageUtil.initPage(pageVO), PageUtil.initWrapper(entity, searchVO));
    }
}
