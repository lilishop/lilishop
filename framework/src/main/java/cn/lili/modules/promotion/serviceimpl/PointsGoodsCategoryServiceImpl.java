package cn.lili.modules.promotion.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.promotion.entity.dos.PointsGoodsCategory;
import cn.lili.modules.promotion.mapper.PointsGoodsCategoryMapper;
import cn.lili.modules.promotion.service.PointsGoodsCategoryService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

/**
 * 积分商品分类业务层实现
 *
 * @author paulG
 * @since 2020/8/21
 **/
@Slf4j
@Service
@RequiredArgsConstructor
public class PointsGoodsCategoryServiceImpl implements PointsGoodsCategoryService {

    /** 积分商品分类持久层 */
    private final PointsGoodsCategoryMapper pointsGoodsCategoryMapper;

    @Override
    public boolean addCategory(PointsGoodsCategory pointsGoodsCategory) {
        this.checkNameDuplicate(pointsGoodsCategory.getName(), null);
        return pointsGoodsCategoryMapper.insert(pointsGoodsCategory) > 0;
    }

    @Override
    public boolean updateCategory(PointsGoodsCategory pointsGoodsCategory) {
        this.checkExist(pointsGoodsCategory.getId());
        this.checkNameDuplicate(pointsGoodsCategory.getName(), pointsGoodsCategory.getId());
        return pointsGoodsCategoryMapper.updateById(pointsGoodsCategory) > 0;
    }

    @Override
    public boolean deleteCategory(String id) {
        return pointsGoodsCategoryMapper.deleteById(id) > 0;
    }

    @Override
    public IPage<PointsGoodsCategory> getCategoryByPage(String name, PageVO page) {
        LambdaQueryWrapper<PointsGoodsCategory> queryWrapper = new LambdaQueryWrapper<>();
        if (CharSequenceUtil.isNotEmpty(name)) {
            queryWrapper.like(PointsGoodsCategory::getName, name);
        }
        page.setOrder("ASC");
        page.setSort("sort_order");
        return pointsGoodsCategoryMapper.selectPage(PageUtil.initPage(page), queryWrapper);
    }

    @Override
    public PointsGoodsCategory getCategoryDetail(String id) {
        return this.checkExist(id);
    }

    /**
     * 校验积分商品分类名称是否重复。
     *
     * @param name 分类名称
     * @param id   更新时排除的分类 ID
     */
    private void checkNameDuplicate(String name, String id) {
        LambdaQueryWrapper<PointsGoodsCategory> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(PointsGoodsCategory::getName, name);
        if (id != null) {
            queryWrapper.ne(PointsGoodsCategory::getId, id);
        }
        if (pointsGoodsCategoryMapper.selectOne(queryWrapper) != null) {
            log.error("当前积分商品分类名称" + name + "已存在！");
            throw new ServiceException(ResultCode.POINT_GOODS_CATEGORY_EXIST);
        }
    }

    /**
     * 根据ID检查积分商品分类是否存在，如存在则返回积分商品分类。
     *
     * @param id 积分商品分类ID
     * @return 积分商品分类
     */
    private PointsGoodsCategory checkExist(String id) {
        PointsGoodsCategory category = pointsGoodsCategoryMapper.selectById(id);
        if (category == null) {
            log.error("积分商品分类id为" + id + "的分类不存在");
            throw new ServiceException();
        }
        return category;
    }

}
