package cn.lili.modules.wxchannels.serviceimpl;

import cn.lili.modules.wxchannels.entity.dos.WxChannelGoods;
import cn.lili.modules.wxchannels.entity.dto.WxChannelGoodsSearchParams;
import cn.lili.modules.wxchannels.mapper.WxChannelGoodsMapper;
import cn.lili.modules.wxchannels.service.WxChannelGoodsService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.Collection;
import java.util.List;

/**
 * 视频号小店-商品镜像业务实现
 */
@Service
@RequiredArgsConstructor
public class WxChannelGoodsServiceImpl implements WxChannelGoodsService {

    /** 视频号商品镜像数据访问 */
    private final WxChannelGoodsMapper wxChannelGoodsMapper;

    @Override
    public WxChannelGoods getOne(Wrapper<WxChannelGoods> queryWrapper) {
        return wxChannelGoodsMapper.selectOne(queryWrapper);
    }

    @Override
    public List<WxChannelGoods> list(Wrapper<WxChannelGoods> queryWrapper) {
        return wxChannelGoodsMapper.selectList(queryWrapper);
    }

    @Override
    public boolean saveOrUpdate(WxChannelGoods entity) {
        if (entity.getId() != null && wxChannelGoodsMapper.selectById(entity.getId()) != null) {
            return wxChannelGoodsMapper.updateById(entity) > 0;
        }
        return wxChannelGoodsMapper.insert(entity) > 0;
    }

    @Override
    public boolean updateById(WxChannelGoods entity) {
        return wxChannelGoodsMapper.updateById(entity) > 0;
    }

    @Override
    public boolean removeById(String id) {
        return wxChannelGoodsMapper.deleteById(id) > 0;
    }

    @Override
    public boolean removeByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return false;
        }
        return wxChannelGoodsMapper.deleteByIds(ids) > 0;
    }

    @Override
    public IPage<WxChannelGoods> page(WxChannelGoodsSearchParams params) {
        return wxChannelGoodsMapper.selectPage(PageUtil.initPage(params), params.queryWrapper().orderByDesc("create_time"));
    }
}
