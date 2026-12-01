package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.StudioCommodity;
import cn.lili.modules.goods.mapper.StudioCommodityMapper;
import cn.lili.modules.goods.service.StudioCommodityService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 直播间-商品关联业务层实现
 *
 * @author Bulbasaur
 * @since 2021/5/17 3:20 下午
 */
@Service
@RequiredArgsConstructor
public class StudioCommodityServiceImpl implements StudioCommodityService {

    /** 直播间商品关联数据访问 */
    private final StudioCommodityMapper studioCommodityMapper;

    @Override
    public boolean save(StudioCommodity studioCommodity) {
        return studioCommodityMapper.insert(studioCommodity) > 0;
    }

    @Override
    public boolean existsByRoomIdAndGoodsId(Integer roomId, Integer goodsId) {
        return studioCommodityMapper.selectOne(Wrappers.<StudioCommodity>lambdaQuery()
                .eq(StudioCommodity::getRoomId, roomId)
                .eq(StudioCommodity::getGoodsId, goodsId)) != null;
    }

    @Override
    public boolean deleteByRoomIdAndGoodsId(Integer roomId, Integer goodsId) {
        return studioCommodityMapper.delete(Wrappers.<StudioCommodity>lambdaQuery()
                .eq(StudioCommodity::getRoomId, roomId)
                .eq(StudioCommodity::getGoodsId, goodsId)) > 0;
    }

}
