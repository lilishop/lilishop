package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.CategorySpecification;
import cn.lili.modules.goods.mapper.CategorySpecificationMapper;
import cn.lili.modules.goods.service.CategorySpecificationService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 商品分类规格业务层实现
 *
 * @author pikachu
 * @since 2020-02-23 15:18:56
 */
@Service
@RequiredArgsConstructor
public class CategorySpecificationServiceImpl implements CategorySpecificationService {

    /** 分类规格关联数据访问 */
    private final CategorySpecificationMapper categorySpecificationMapper;

    @Override
    public void deleteByCategoryId(String categoryId) {
        categorySpecificationMapper.delete(Wrappers.<CategorySpecification>lambdaQuery()
                .eq(CategorySpecification::getCategoryId, categoryId));
    }

}
