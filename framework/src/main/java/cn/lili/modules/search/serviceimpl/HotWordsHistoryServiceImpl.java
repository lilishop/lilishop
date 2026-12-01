package cn.lili.modules.search.serviceimpl;

import cn.lili.common.utils.DateUtil;
import cn.lili.modules.search.entity.dos.HotWordsHistory;
import cn.lili.modules.search.entity.dto.HotWordsSearchParams;
import cn.lili.modules.search.mapper.HotWordsHistoryMapper;
import cn.lili.modules.search.service.HotWordsHistoryService;
import cn.lili.modules.search.service.HotWordsService;
import cn.lili.modules.statistics.entity.enums.SearchTypeEnum;
import cn.lili.modules.statistics.util.StatisticsDateUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.*;

/**
 * 历史热词
 *
 * @author paulG
 * @since 2020/10/15
 **/
@Service
@RequiredArgsConstructor
public class HotWordsHistoryServiceImpl implements HotWordsHistoryService {

    /** 热词数量上限，避免前端传入超大值造成全表扫描 */
    private static final int MAX_TOP = 500;
    /** 默认返回的热词数量 */
    private static final int DEFAULT_TOP = 50;

    /** 历史热词数据访问 */
    private final HotWordsHistoryMapper hotWordsHistoryMapper;
    /** 实时热词服务 */
    private final HotWordsService hotWordsService;

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveBatch(Collection<HotWordsHistory> entityList) {
        if (entityList == null || entityList.isEmpty()) {
            return false;
        }
        hotWordsHistoryMapper.insert(entityList);
        return true;
    }

    @Override
    public List<HotWordsHistory> statistics(HotWordsSearchParams hotWordsSearchParams) {
        int top = limitTop(hotWordsSearchParams.getTop());
        if (SearchTypeEnum.TODAY.name().equals(hotWordsSearchParams.getSearchType())) {
            return hotWordsService.getHotWordsVO(top);
        }
        QueryWrapper queryWrapper = hotWordsSearchParams.queryWrapper();

        queryWrapper.groupBy("keywords");
        queryWrapper.orderByDesc("score");
        queryWrapper.last("limit " + top);
        List<HotWordsHistory> list = hotWordsHistoryMapper.statistics(queryWrapper);
        return list;
    }

    @Override
    public List<HotWordsHistory> queryByDay(Date queryTime) {
        QueryWrapper queryWrapper = new QueryWrapper();

        Date[] dates = StatisticsDateUtil.getDateArray(queryTime);
        queryWrapper.between("create_time", dates[0], dates[1]);
        return hotWordsHistoryMapper.selectList(queryWrapper);
    }

    /**
     * 规范化热词查询条数，空值或非正数回退默认值，超过上限时截断为最大允许条数。
     *
     * @param top 请求的热词数量
     * @return 规范化后的热词数量
     */
    private int limitTop(Integer top) {
        if (top == null || top <= 0) {
            return DEFAULT_TOP;
        }
        return Math.min(top, MAX_TOP);
    }

}
