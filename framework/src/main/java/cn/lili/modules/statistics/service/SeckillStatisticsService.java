package cn.lili.modules.statistics.service;

/**
 * 秒杀统计
 *
 * @author Chopper
 * @since 2020/11/18 9:45 上午
 */
public interface SeckillStatisticsService {


    /**
     * 获取当前可参与的活动数量
     *
     * @return 可参与活动数量
     */
    long getApplyNum();

}