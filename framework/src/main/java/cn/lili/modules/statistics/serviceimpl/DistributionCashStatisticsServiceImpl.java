package cn.lili.modules.statistics.serviceimpl;

import cn.lili.modules.distribution.entity.dos.DistributionCash;
import cn.lili.modules.statistics.mapper.DistributionCashStatisticsMapper;
import cn.lili.modules.statistics.service.DistributionCashStatisticsService;
import cn.lili.modules.wallet.entity.enums.WithdrawStatusEnum;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 分销佣金统计层实现
 *
 * @author pikachu
 * @since 2020-03-126 18:04:56
 */
@Service
@RequiredArgsConstructor
public class DistributionCashStatisticsServiceImpl implements DistributionCashStatisticsService {

    /** 分销佣金统计数据访问层 */
    private final DistributionCashStatisticsMapper distributionCashStatisticsMapper;

    @Override
    public long newDistributionCash() {
        return distributionCashStatisticsMapper.selectCount(Wrappers.<DistributionCash>lambdaQuery()
                .eq(DistributionCash::getDistributionCashStatus, WithdrawStatusEnum.APPLY.name()));
    }
}