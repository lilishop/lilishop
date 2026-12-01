package cn.lili.modules.statistics.serviceimpl;

import cn.lili.common.utils.DateUtil;
import cn.lili.common.utils.StringUtils;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.order.entity.dos.StoreFlow;
import cn.lili.modules.order.order.entity.enums.FlowTypeEnum;
import cn.lili.modules.statistics.entity.dto.StatisticsQueryParam;
import cn.lili.modules.statistics.entity.enums.TimeTypeEnum;
import cn.lili.modules.statistics.entity.vo.RefundOrderStatisticsDataVO;
import cn.lili.modules.statistics.mapper.RefundOrderStatisticsMapper;
import cn.lili.modules.statistics.service.RefundOrderStatisticsService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.math.BigDecimal;

/**
 * 退款订单统计业务层实现
 *
 * @author Bulbasaur
 * @since 2020/12/10 11:30
 */
@Service
@RequiredArgsConstructor
public class RefundOrderStatisticsServiceImpl implements RefundOrderStatisticsService {

    /** 退款订单统计数据访问层 */
    private final RefundOrderStatisticsMapper refundOrderStatisticsMapper;

    @Override
    public IPage<RefundOrderStatisticsDataVO> getRefundOrderStatisticsData(PageVO pageVO, StatisticsQueryParam statisticsQueryParam) {
        return refundOrderStatisticsMapper.getRefundStatisticsData(PageUtil.initPage(pageVO), getQueryWrapper(statisticsQueryParam));
    }

    @Override
    public BigDecimal getRefundOrderStatisticsPrice(StatisticsQueryParam statisticsQueryParam) {
        BigDecimal total = refundOrderStatisticsMapper.sumRefundPrice(getQueryWrapper(statisticsQueryParam));
        return total == null ? BigDecimal.ZERO : total;
    }

    /**
     * 按统计时间粒度与店铺条件构造退款流水查询包装器
     *
     * @param statisticsQueryParam 统计查询参数
     * @return 退款流水 Lambda 查询包装器
     */
    private LambdaQueryWrapper<StoreFlow> getQueryWrapper(StatisticsQueryParam statisticsQueryParam) {
        LambdaQueryWrapper<StoreFlow> queryWrapper = Wrappers.lambdaQuery();

        // 判断搜索类型是：年、月
        if (TimeTypeEnum.MONTH.name().equals(statisticsQueryParam.getTimeType())) {
            queryWrapper.between(StoreFlow::getCreateTime,
                    DateUtil.getBeginTime(statisticsQueryParam.getYear(), statisticsQueryParam.getMonth()),
                    DateUtil.getEndTime(statisticsQueryParam.getYear(), statisticsQueryParam.getMonth()));
        } else {
            queryWrapper.between(StoreFlow::getCreateTime,
                    DateUtil.getBeginTime(statisticsQueryParam.getYear(), 1),
                    DateUtil.getEndTime(statisticsQueryParam.getYear(), 12));
        }

        // 设置店铺ID
        queryWrapper.eq(!StringUtils.isEmpty(statisticsQueryParam.getStoreId()), StoreFlow::getStoreId, statisticsQueryParam.getStoreId());

        // 设置为退款查询
        queryWrapper.eq(StoreFlow::getFlowType, FlowTypeEnum.REFUND.name());
        return queryWrapper;
    }
}
