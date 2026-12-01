package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.GoodsUnit;
import cn.lili.modules.goods.mapper.GoodsUnitMapper;
import cn.lili.modules.goods.service.GoodsUnitService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.Collection;
import java.util.List;

/**
 * 计量单位业务层实现
 *
 * @author Bulbasaur
 * @since 2020/11/26 16:13
 */
@Service
@RequiredArgsConstructor
public class GoodsUnitServiceImpl implements GoodsUnitService {

    /** 商品计量单位数据访问 */
    private final GoodsUnitMapper goodsUnitMapper;

    @Override
    public GoodsUnit getById(String id) {
        return goodsUnitMapper.selectById(id);
    }

    @Override
    public List<GoodsUnit> list() {
        return goodsUnitMapper.selectList(null);
    }

    @Override
    public IPage<GoodsUnit> page(IPage<GoodsUnit> page) {
        return goodsUnitMapper.selectPage(page, null);
    }

    @Override
    public boolean save(GoodsUnit goodsUnit) {
        return goodsUnitMapper.insert(goodsUnit) > 0;
    }

    @Override
    public boolean updateById(GoodsUnit goodsUnit) {
        return goodsUnitMapper.updateById(goodsUnit) > 0;
    }

    @Override
    public boolean removeByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return false;
        }
        return goodsUnitMapper.delete(Wrappers.<GoodsUnit>lambdaQuery().in(GoodsUnit::getId, ids)) > 0;
    }

}
