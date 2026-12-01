package cn.lili.modules.statistics.serviceimpl;

import cn.hutool.core.date.DateTime;
import cn.hutool.core.date.DateUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.member.entity.dos.MemberEvaluation;
import cn.lili.modules.statistics.mapper.MemberEvaluationStatisticsMapper;
import cn.lili.modules.statistics.service.MemberEvaluationStatisticsService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.Objects;

/**
 * 客户商品评价业务层实现
 *
 * @author Bulbasaur
 * @since 2020-02-25 14:10:16
 */
@Service
@RequiredArgsConstructor
public class MemberEvaluationStatisticsServiceImpl implements MemberEvaluationStatisticsService {

    /** 会员评价统计数据访问层 */
    private final MemberEvaluationStatisticsMapper memberEvaluationStatisticsMapper;

    @Override
    public long todayMemberEvaluation() {
        return memberEvaluationStatisticsMapper.selectCount(Wrappers.<MemberEvaluation>lambdaQuery()
                .ge(MemberEvaluation::getCreateTime, DateUtil.beginOfDay(new DateTime())));
    }

    @Override
    public long getWaitReplyNum() {
        LambdaQueryWrapper<MemberEvaluation> queryWrapper = Wrappers.lambdaQuery();
        queryWrapper.eq(CharSequenceUtil.equals(Objects.requireNonNull(UserContext.getCurrentUser()).getRole().name(), UserEnums.STORE.name()),
                MemberEvaluation::getStoreId, UserContext.requireCurrentStoreId());
        queryWrapper.eq(MemberEvaluation::isReplyStatus, false);
        return memberEvaluationStatisticsMapper.selectCount(queryWrapper);
    }
}