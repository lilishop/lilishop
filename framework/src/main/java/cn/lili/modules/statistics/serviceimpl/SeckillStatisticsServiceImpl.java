package cn.lili.modules.statistics.serviceimpl;

import cn.hutool.core.date.DateUtil;
import cn.lili.modules.promotion.entity.dos.Seckill;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.tools.PromotionTools;
import cn.lili.modules.statistics.mapper.SeckillStatisticsMapper;
import cn.lili.modules.statistics.service.SeckillStatisticsService;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 秒杀活动统计业务层实现
 *
 * @author Chopper
 * @since 2020/8/21
 */
@Service
@RequiredArgsConstructor
public class SeckillStatisticsServiceImpl implements SeckillStatisticsService {

    /** 秒杀活动统计数据访问层 */
    private final SeckillStatisticsMapper seckillStatisticsMapper;

    @Override
    public long getApplyNum() {
        QueryWrapper<Seckill> queryWrapper = Wrappers.query();
        // 秒杀申请时间未超过当前时间
        queryWrapper.lambda().ge(Seckill::getApplyEndTime, DateUtil.date());
        queryWrapper.and(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.START));
        return seckillStatisticsMapper.selectCount(queryWrapper);
    }
}