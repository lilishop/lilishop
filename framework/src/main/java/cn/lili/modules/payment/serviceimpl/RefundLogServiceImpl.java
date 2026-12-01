package cn.lili.modules.payment.serviceimpl;

import cn.lili.common.utils.StringUtils;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.payment.entity.RefundLog;
import cn.lili.modules.payment.mapper.RefundLogMapper;
import cn.lili.modules.payment.service.RefundLogService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 退款日志 业务实现
 *
 * @author Chopper
 * @since 2020-12-19 09:25
 */
@Service
@RequiredArgsConstructor
public class RefundLogServiceImpl implements RefundLogService {

    /** 退款日志存储层 */
    private final RefundLogMapper refundLogMapper;

    @Override
    public RefundLog getById(String id) {
        return refundLogMapper.selectById(id);
    }

    @Override
    public boolean save(RefundLog refundLog) {
        return refundLogMapper.insert(refundLog) > 0;
    }

    @Override
    public boolean saveOrUpdate(RefundLog refundLog) {
        if (StringUtils.isEmpty(refundLog.getId()) || refundLogMapper.selectById(refundLog.getId()) == null) {
            return refundLogMapper.insert(refundLog) > 0;
        }
        return refundLogMapper.updateById(refundLog) > 0;
    }

    @Override
    public long count(Wrapper<RefundLog> queryWrapper) {
        Long count = refundLogMapper.selectCount(queryWrapper);
        return count == null ? 0L : count;
    }

    @Override
    public RefundLog getOne(Wrapper<RefundLog> queryWrapper) {
        return refundLogMapper.selectOne(queryWrapper, false);
    }

    @Override
    public RefundLog queryByAfterSaleSn(String sn) {
        return refundLogMapper.selectOne(new LambdaQueryWrapper<RefundLog>().eq(RefundLog::getAfterSaleNo, sn), false);
    }

    @Override
    public IPage<RefundLog> getByPage(RefundLog entity, SearchVO searchVO, PageVO pageVO) {
        return refundLogMapper.selectPage(PageUtil.initPage(pageVO), PageUtil.initWrapper(entity, searchVO));
    }
}
