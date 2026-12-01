package cn.lili.modules.wxchannels.serviceimpl;

import cn.lili.modules.wxchannels.entity.dos.WxChannelOrder;
import cn.lili.modules.wxchannels.entity.dto.WxChannelOrderSearchParams;
import cn.lili.modules.wxchannels.mapper.WxChannelOrderMapper;
import cn.lili.modules.wxchannels.service.WxChannelOrderService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 视频号小店-订单业务实现
 */
@Service
@RequiredArgsConstructor
public class WxChannelOrderServiceImpl implements WxChannelOrderService {

    /** 视频号订单数据访问 */
    private final WxChannelOrderMapper wxChannelOrderMapper;

    @Override
    public WxChannelOrder getById(String id) {
        return wxChannelOrderMapper.selectById(id);
    }

    @Override
    public List<WxChannelOrder> list(Wrapper<WxChannelOrder> queryWrapper) {
        return wxChannelOrderMapper.selectList(queryWrapper);
    }

    @Override
    public IPage<WxChannelOrder> page(WxChannelOrderSearchParams params) {
        return wxChannelOrderMapper.selectPage(PageUtil.initPage(params), params.queryWrapper().orderByDesc("create_time"));
    }
}
