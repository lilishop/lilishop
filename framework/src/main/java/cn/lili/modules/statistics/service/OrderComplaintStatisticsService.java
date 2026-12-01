package cn.lili.modules.statistics.service;

/**
 * 交易投诉统计
 *
 * @author paulG
 * @since 2020/12/4
 **/
public interface OrderComplaintStatisticsService {

    /**
     * 待处理投诉数量
     *
     * @return 待处理投诉数量
     */
    long waitComplainNum();
}
