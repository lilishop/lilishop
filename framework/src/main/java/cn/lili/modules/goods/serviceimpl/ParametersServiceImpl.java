package cn.lili.modules.goods.serviceimpl;

import cn.hutool.core.util.StrUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.CategoryParameter;
import cn.lili.modules.goods.entity.dos.Parameters;
import cn.lili.modules.goods.entity.dto.GoodsParamsDTO;
import cn.lili.modules.goods.entity.dto.GoodsParamsSearchDTO;
import cn.lili.modules.goods.mapper.ParametersMapper;
import cn.lili.modules.goods.service.CategoryParameterService;
import cn.lili.modules.goods.service.ParametersService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.beans.BeanUtils;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * 商品参数定义及分类关联服务，不回写商品已保存的参数内容或发送商品索引消息。
 *
 * @author pikachu
 * @since 2020-03-02 16:18:56
 */
@Service
@RequiredArgsConstructor
public class ParametersServiceImpl implements ParametersService {

    /** 商品参数数据访问 */
    private final ParametersMapper parametersMapper;

    /** 分类参数关联服务 */
    private final CategoryParameterService categoryParameterService;

    @Override
    public boolean removeById(String id) {
        return parametersMapper.deleteById(id) > 0;
    }

    @Override
    public IPage<Parameters> parametersPage(GoodsParamsSearchDTO goodsParamsSearchDTO) {
        LambdaQueryWrapper<Parameters> queryWrapper = Wrappers.lambdaQuery();
        if (StrUtil.isNotBlank(goodsParamsSearchDTO.getParamName())) {
            queryWrapper.like(Parameters::getParamName, goodsParamsSearchDTO.getParamName());
        }

        queryWrapper.orderByDesc(Parameters::getCreateTime);
        return parametersMapper.selectPage(PageUtil.initPage(goodsParamsSearchDTO), queryWrapper);
    }

    @Override
    public boolean addParameter(GoodsParamsDTO goodsParamsDTO) {
        Parameters parameters = new Parameters();
        BeanUtils.copyProperties(goodsParamsDTO, parameters);
        boolean isSave = parametersMapper.insert(parameters) > 0;
        List<String> categoryIds = new ArrayList<>();
        for (CategoryParameter categoryParameter : goodsParamsDTO.getCategoryParameterList()) {
            categoryIds.add(categoryParameter.getCategoryId());
        }
        categoryParameterService.saveCategoryParameterList(parameters.getId(), categoryIds);
        return isSave;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateParameter(GoodsParamsDTO goodsParamsDTO) {
        Parameters origin = parametersMapper.selectById(goodsParamsDTO.getId());
        if (origin == null) {
            throw new ServiceException(ResultCode.CATEGORY_NOT_EXIST);
        }

        boolean isUpdate = parametersMapper.updateById(goodsParamsDTO) > 0;
        List<String> categoryIds = new ArrayList<>();
        for (CategoryParameter categoryParameter : goodsParamsDTO.getCategoryParameterList()) {
            categoryIds.add(categoryParameter.getCategoryId());
        }
        categoryParameterService.saveCategoryParameterList(goodsParamsDTO.getId(), categoryIds);
        return isUpdate;
    }

    @Override
    public GoodsParamsDTO getGoodsParamsDTO(String id) {
        GoodsParamsDTO goodsParamsDTO = new GoodsParamsDTO();
        Parameters parameters = parametersMapper.selectById(id);
        BeanUtils.copyProperties(parameters, goodsParamsDTO);
        goodsParamsDTO.setCategoryParameterList(categoryParameterService.getCategoryParamListByParameterId(parameters.getId()));
        return goodsParamsDTO;
    }

    @Override
    public List<Parameters> getParametersByCategoryId(String categoryId) {
        List<CategoryParameter> categoryParameterList = categoryParameterService.getCategoryParamList(categoryId);
        List<String> parametersId = new ArrayList<>();
        for (CategoryParameter categoryParameter : categoryParameterList) {
            parametersId.add(categoryParameter.getParameterId());
        }
        if (parametersId.isEmpty()) {
            return Collections.emptyList();
        }
        return parametersMapper.selectList(Wrappers.<Parameters>lambdaQuery().in(Parameters::getId, parametersId));
    }

}
