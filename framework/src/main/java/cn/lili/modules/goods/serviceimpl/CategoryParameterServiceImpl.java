package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.CategoryParameter;
import cn.lili.modules.goods.mapper.CategoryParameterMapper;
import cn.lili.modules.goods.service.CategoryParameterService;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;

/**
 * 分类参数业务层实现
 *
 * @author Bulbasaur
 * @since 2020/12/10 10:05 上午
 */
@Service
@RequiredArgsConstructor
public class CategoryParameterServiceImpl implements CategoryParameterService {

    /** 分类参数关联数据访问 */
    private final CategoryParameterMapper categoryParameterMapper;

    @Override
    public List<CategoryParameter> getCategoryParamList(String categoryId) {
        return categoryParameterMapper.selectList(Wrappers.<CategoryParameter>lambdaQuery()
                .eq(CategoryParameter::getCategoryId, categoryId));
    }

    @Override
    public List<CategoryParameter> getCategoryParamListByParameterId(String parameterId) {
        return categoryParameterMapper.selectList(Wrappers.<CategoryParameter>lambdaQuery()
                .eq(CategoryParameter::getParameterId, parameterId));
    }

    @Override
    public void deleteByCategoryId(String categoryId) {
        categoryParameterMapper.delete(Wrappers.<CategoryParameter>lambdaQuery()
                .eq(CategoryParameter::getCategoryId, categoryId));
    }

    @Override
    public void deleteByParameterId(String parameterId) {
        categoryParameterMapper.delete(Wrappers.<CategoryParameter>lambdaQuery()
                .eq(CategoryParameter::getParameterId, parameterId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void saveCategoryParameterList(String parameterId, List<String> categoryIds) {
        this.deleteByParameterId(parameterId);
        if (categoryIds != null && !categoryIds.isEmpty()) {
            for (String categoryId : categoryIds) {
                categoryParameterMapper.insert(new CategoryParameter(categoryId, parameterId));
            }
        }
    }

}
