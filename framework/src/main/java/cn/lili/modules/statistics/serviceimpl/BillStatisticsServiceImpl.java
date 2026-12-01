package cn.lili.modules.statistics.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.statistics.mapper.BillStatisticsMapper;
import cn.lili.modules.statistics.service.BillStatisticsService;
import cn.lili.modules.store.entity.dos.Bill;
import cn.lili.modules.store.entity.enums.BillStatusEnum;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.Objects;

/**
 * 结算单统计
 *
 * @author Chopper
 * @since 2020/11/17 4:28 下午
 */
@Service
@RequiredArgsConstructor
public class BillStatisticsServiceImpl implements BillStatisticsService {

    /** 结算单统计数据访问层 */
    private final BillStatisticsMapper billStatisticsMapper;

    @Override
    public long billNum(BillStatusEnum billStatusEnum) {
        LambdaQueryWrapper<Bill> queryWrapper = Wrappers.lambdaQuery();
        queryWrapper.eq(Bill::getBillStatus, billStatusEnum.name());
        queryWrapper.eq(CharSequenceUtil.equals(Objects.requireNonNull(UserContext.getCurrentUser()).getRole().name(), UserEnums.STORE.name()),
                Bill::getStoreId, UserContext.requireCurrentStoreId());
        return billStatisticsMapper.selectCount(queryWrapper);
    }
}
