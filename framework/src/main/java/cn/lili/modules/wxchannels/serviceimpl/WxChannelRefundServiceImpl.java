package cn.lili.modules.wxchannels.serviceimpl;

import cn.lili.modules.wxchannels.entity.dos.WxChannelRefund;
import cn.lili.modules.wxchannels.entity.dto.WxChannelRefundSearchParams;
import cn.lili.modules.wxchannels.mapper.WxChannelRefundMapper;
import cn.lili.modules.wxchannels.service.WxChannelRefundService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 视频号小店-退单业务实现
 */
@Service
@RequiredArgsConstructor
public class WxChannelRefundServiceImpl implements WxChannelRefundService {

    /** 视频号退单数据访问 */
    private final WxChannelRefundMapper wxChannelRefundMapper;

    @Override
    public WxChannelRefund getById(String id) {
        return wxChannelRefundMapper.selectById(id);
    }

    @Override
    public List<WxChannelRefund> list(Wrapper<WxChannelRefund> queryWrapper) {
        return wxChannelRefundMapper.selectList(queryWrapper);
    }

    @Override
    public IPage<WxChannelRefund> page(WxChannelRefundSearchParams params) {
        return wxChannelRefundMapper.selectPage(PageUtil.initPage(params), params.queryWrapper().orderByDesc("create_time"));
    }
}
