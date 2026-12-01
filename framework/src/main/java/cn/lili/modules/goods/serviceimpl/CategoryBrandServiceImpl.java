package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.Category;
import cn.lili.modules.goods.entity.dos.CategoryBrand;
import cn.lili.modules.goods.entity.vos.CategoryBrandVO;
import cn.lili.modules.goods.mapper.CategoryBrandMapper;
import cn.lili.modules.goods.service.CategoryBrandService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 规格项业务层实现
 *
 * @author pikachu
 * @since 2020-02-18 16:18:56
 */
@Service
@RequiredArgsConstructor
public class CategoryBrandServiceImpl implements CategoryBrandService {

    /** 分类品牌关联数据访问 */
    private final CategoryBrandMapper categoryBrandMapper;

    @Override
    public List<CategoryBrandVO> getCategoryBrandList(String categoryId) {
        return categoryBrandMapper.getCategoryBrandList(categoryId);
    }

    @Override
    public void deleteByCategoryId(String categoryId) {
        categoryBrandMapper.delete(Wrappers.<CategoryBrand>lambdaQuery()
                .eq(CategoryBrand::getCategoryId, categoryId));
    }

    @Override
    public List<Category> getBrandCategoryList(String brandId) {
        return categoryBrandMapper.getBrandCategoryList(brandId);
    }

    @Override
    public void deleteByBrandId(String brandId) {
        categoryBrandMapper.delete(Wrappers.<CategoryBrand>lambdaQuery()
                .eq(CategoryBrand::getBrandId, brandId));
    }

    @Override
    public List<CategoryBrand> getCategoryBrandListByBrandId(List<String> brandId) {
        return categoryBrandMapper.selectList(Wrappers.<CategoryBrand>lambdaQuery()
                .in(CategoryBrand::getBrandId, brandId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void saveCategoryBrandList(String categoryId, List<String> brandIds) {
        // 删除分类品牌绑定信息
        this.deleteByCategoryId(categoryId);
        // 绑定品牌信息
        if (brandIds != null && !brandIds.isEmpty()) {
            for (String brandId : brandIds) {
                categoryBrandMapper.insert(new CategoryBrand(categoryId, brandId));
            }
        }
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void saveBrandCategoryList(String brandId, List<String> categoryIds) {
        this.deleteByBrandId(brandId);
        if (categoryIds != null && !categoryIds.isEmpty()) {
            for (String categoryId : categoryIds) {
                categoryBrandMapper.insert(new CategoryBrand(categoryId, brandId));
            }
        }
    }

}
