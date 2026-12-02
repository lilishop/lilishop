package cn.lili.modules.distribution.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.distribution.entity.dos.DistributionWalletLog;
import cn.lili.modules.distribution.mapper.DistributionWalletLogMapper;
import cn.lili.modules.distribution.service.DistributionWalletLogService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 分销钱包流水服务实现
 *
 * @author Bulbasaur
 * @since 2026-07-28
 */
@Service
@RequiredArgsConstructor
public class DistributionWalletLogServiceImpl implements DistributionWalletLogService {

    /** 分销钱包流水数据访问层 */
    private final DistributionWalletLogMapper distributionWalletLogMapper;

    @Override
    public IPage<DistributionWalletLog> pageByDistribution(String distributionId, String bizType, String bizSn, PageVO page) {
        LambdaQueryWrapper<DistributionWalletLog> wrapper = new LambdaQueryWrapper<>();
        wrapper.eq(CharSequenceUtil.isNotEmpty(distributionId), DistributionWalletLog::getDistributionId, distributionId);
        wrapper.eq(CharSequenceUtil.isNotEmpty(bizType), DistributionWalletLog::getBizType, bizType);
        wrapper.eq(CharSequenceUtil.isNotEmpty(bizSn), DistributionWalletLog::getBizSn, bizSn);
        wrapper.orderByDesc(DistributionWalletLog::getCreateTime);
        return distributionWalletLogMapper.selectPage(PageUtil.initPage(page), wrapper);
    }
}
