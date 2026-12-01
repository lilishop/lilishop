package cn.lili.modules.order.order.serviceimpl;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.order.entity.dos.OrderComplaintCommunication;
import cn.lili.modules.order.order.entity.vo.OrderComplaintCommunicationSearchParams;
import cn.lili.modules.order.order.entity.vo.OrderComplaintCommunicationVO;
import cn.lili.modules.order.order.mapper.OrderComplainCommunicationMapper;
import cn.lili.modules.order.order.service.OrderComplaintCommunicationService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 交易投诉通信业务层实现
 *
 * @author paulG
 * @since 2020/12/5
 **/
@Service
@RequiredArgsConstructor
public class OrderComplaintCommunicationServiceImpl implements OrderComplaintCommunicationService {

    /** 投诉通信数据访问层 */
    private final OrderComplainCommunicationMapper orderComplainCommunicationMapper;

    @Override
    public List<OrderComplaintCommunication> list(Wrapper<OrderComplaintCommunication> queryWrapper) {
        return orderComplainCommunicationMapper.selectList(queryWrapper);
    }

    @Override
    public boolean addCommunication(OrderComplaintCommunicationVO communicationVO) {
        return orderComplainCommunicationMapper.insert(communicationVO) > 0;
    }

    @Override
    public IPage<OrderComplaintCommunication> getCommunication(OrderComplaintCommunicationSearchParams searchParams, PageVO pageVO) {
        return orderComplainCommunicationMapper.selectPage(PageUtil.initPage(pageVO), searchParams.lambdaQueryWrapper());
    }
}
