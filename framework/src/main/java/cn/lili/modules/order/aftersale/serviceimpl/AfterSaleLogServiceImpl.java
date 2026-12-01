package cn.lili.modules.order.aftersale.serviceimpl;

import cn.lili.modules.order.aftersale.entity.dos.AfterSaleLog;
import cn.lili.modules.order.aftersale.mapper.AfterSaleLogMapper;
import cn.lili.modules.order.aftersale.service.AfterSaleLogService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 订单日志业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 7:37 下午
 */
@Service
@RequiredArgsConstructor
public class AfterSaleLogServiceImpl implements AfterSaleLogService {

    /** 售后日志数据访问层 */
    private final AfterSaleLogMapper afterSaleLogMapper;

    @Override
    public boolean save(AfterSaleLog entity) {
        return afterSaleLogMapper.insert(entity) > 0;
    }

    @Override
    public List<AfterSaleLog> getAfterSaleLog(String sn) {
        return afterSaleLogMapper.selectList(Wrappers.<AfterSaleLog>lambdaQuery()
                .eq(AfterSaleLog::getSn, sn));
    }
}
