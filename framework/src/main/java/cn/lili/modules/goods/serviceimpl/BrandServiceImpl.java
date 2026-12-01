package cn.lili.modules.goods.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.Brand;
import cn.lili.modules.goods.entity.dos.CategoryBrand;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dto.BrandPageDTO;
import cn.lili.modules.goods.entity.vos.BrandVO;
import cn.lili.modules.goods.mapper.BrandMapper;
import cn.lili.modules.goods.service.BrandService;
import cn.lili.modules.goods.service.CategoryBrandService;
import cn.lili.modules.goods.service.CategoryService;
import cn.lili.modules.goods.service.GoodsService;
import cn.lili.mybatis.util.PageUtil;
import com.alibaba.fastjson2.JSON;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;

/**
 * 商品品牌业务层实现
 *
 * @author pikachu
 * @since 2020-02-18 16:18:56
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class BrandServiceImpl implements BrandService {

    /** 品牌数据访问 */
    private final BrandMapper brandMapper;

    /** 分类品牌绑定服务 */
    private final CategoryBrandService categoryBrandService;

    /** 商品分类服务 */
    private final CategoryService categoryService;

    /** 商品服务 */
    private final GoodsService goodsService;

    @Override
    public Brand getById(String id) {
        return brandMapper.selectById(id);
    }

    @Override
    public List<Brand> listByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return Collections.emptyList();
        }
        return brandMapper.selectList(Wrappers.<Brand>lambdaQuery().in(Brand::getId, ids));
    }

    @Override
    public IPage<Brand> getBrandsByPage(BrandPageDTO page) {
        LambdaQueryWrapper<Brand> queryWrapper = Wrappers.lambdaQuery();
        if (page.getName() != null) {
            queryWrapper.like(Brand::getName, page.getName());
        }
        return brandMapper.selectPage(PageUtil.initPage(page), queryWrapper);
    }

    @Override
    public boolean addBrand(BrandVO brandVO) {
        if (brandMapper.selectOne(Wrappers.<Brand>lambdaQuery().eq(Brand::getName, brandVO.getName())) != null) {
            throw new ServiceException(ResultCode.BRAND_NAME_EXIST_ERROR);
        }
        return brandMapper.insert(brandVO) > 0;
    }

    @Override
    public boolean updateBrand(BrandVO brandVO) {
        this.checkExist(brandVO.getId());
        if (brandMapper.selectOne(Wrappers.<Brand>lambdaQuery()
                .eq(Brand::getName, brandVO.getName())
                .ne(Brand::getId, brandVO.getId())) != null) {
            throw new ServiceException(ResultCode.BRAND_NAME_EXIST_ERROR);
        }
        return brandMapper.updateById(brandVO) > 0;
    }

    @Override
    public boolean brandDisable(String brandId, boolean disable) {
        Brand brand = this.checkExist(brandId);
        // 如果是要禁用，则需要先判定绑定关系
        if (Boolean.TRUE.equals(disable)) {
            List<String> ids = new ArrayList<>();
            ids.add(brandId);
            checkBind(ids);
        }
        brand.setDeleteFlag(disable);
        return brandMapper.updateById(brand) > 0;
    }

    @Override
    public List<Brand> listNotDeleted() {
        return brandMapper.selectList(Wrappers.<Brand>lambdaQuery().eq(Brand::getDeleteFlag, false));
    }

    @Override
    public void deleteBrands(List<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return;
        }
        checkBind(ids);
        brandMapper.delete(Wrappers.<Brand>lambdaQuery().in(Brand::getId, ids));
    }

    /**
     * 校验绑定关系
     *
     * @param brandIds 品牌ID集合
     */
    private void checkBind(List<String> brandIds) {
        // 分类绑定关系查询
        List<CategoryBrand> categoryBrands = categoryBrandService.getCategoryBrandListByBrandId(brandIds);
        if (!categoryBrands.isEmpty()) {
            List<String> categoryIds = categoryBrands.stream().map(CategoryBrand::getCategoryId).collect(Collectors.toList());
            throw new ServiceException(ResultCode.BRAND_USE_DISABLE_ERROR,
                    JSON.toJSONString(categoryService.getCategoryNameByIds(categoryIds)));
        }

        // 商品绑定关系查询
        List<Goods> goods = goodsService.getByBrandIds(brandIds);
        if (!goods.isEmpty()) {
            List<String> goodsNames = goods.stream().map(Goods::getGoodsName).collect(Collectors.toList());
            throw new ServiceException(ResultCode.BRAND_BIND_GOODS_ERROR,
                    JSON.toJSONString(goodsNames));
        }
    }

    /**
     * 校验品牌是否存在
     *
     * @param brandId 品牌ID
     * @return 品牌实体
     */
    private Brand checkExist(String brandId) {
        Brand brand = getById(brandId);
        if (brand == null) {
            log.error("品牌ID为{}的品牌不存在", brandId);
            throw new ServiceException(ResultCode.BRAND_NOT_EXIST);
        }
        return brand;
    }

}
