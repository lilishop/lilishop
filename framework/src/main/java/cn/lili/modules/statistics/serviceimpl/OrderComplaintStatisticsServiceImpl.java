package cn.lili.modules.statistics.serviceimpl;

import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.utils.StringUtils;
import cn.lili.modules.order.aftersale.entity.enums.ComplaintStatusEnum;
import cn.lili.modules.order.order.entity.dos.OrderComplaint;
import cn.lili.modules.statistics.mapper.OrderComplaintStatisticsMapper;
import cn.lili.modules.statistics.service.OrderComplaintStatisticsService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 交易投诉业务层实现
 *
 * @author paulG
 * @since 2020/12/5
 **/
@Service
@RequiredArgsConstructor
public class OrderComplaintStatisticsServiceImpl implements OrderComplaintStatisticsService {

    /** 交易投诉统计数据访问层 */
    private final OrderComplaintStatisticsMapper orderComplaintStatisticsMapper;

    @Override
    public long waitComplainNum() {
        LambdaQueryWrapper<OrderComplaint> queryWrapper = Wrappers.lambdaQuery();
        queryWrapper.ne(OrderComplaint::getComplainStatus, ComplaintStatusEnum.COMPLETE.name());
        queryWrapper.eq(StringUtils.equals(UserContext.getCurrentUser().getRole().name(), UserEnums.STORE.name()),
                OrderComplaint::getStoreId, UserContext.requireCurrentStoreId());
        return orderComplaintStatisticsMapper.selectCount(queryWrapper);
    }
}
