/**
 * 作者：mike
 * 日期：2026-03-30
 */
package cn.lili.modules.goods.serviceimpl;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsGroup;
import cn.lili.modules.goods.mapper.GoodsGroupMapper;
import cn.lili.modules.goods.service.GoodsGroupService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 商品分组业务服务实现类。
 *
 * @author mike
 * @date 2026-03-30
 */
@Service
@RequiredArgsConstructor
public class GoodsGroupServiceImpl implements GoodsGroupService {

    /** 商品分组数据访问 */
    private final GoodsGroupMapper goodsGroupMapper;

    @Override
    public GoodsGroup getById(String id) {
        return goodsGroupMapper.selectById(id);
    }

    @Override
    public boolean save(GoodsGroup goodsGroup) {
        return goodsGroupMapper.insert(goodsGroup) > 0;
    }

    @Override
    public boolean updateById(GoodsGroup goodsGroup) {
        return goodsGroupMapper.updateById(goodsGroup) > 0;
    }

    @Override
    public boolean removeById(String id) {
        return goodsGroupMapper.deleteById(id) > 0;
    }

    @Override
    public IPage<GoodsGroup> getByPage(PageVO pageVO) {
        return goodsGroupMapper.selectPage(
                PageUtil.initPage(pageVO),
                Wrappers.<GoodsGroup>lambdaQuery().orderByDesc(GoodsGroup::getCreateTime)
        );
    }

}
