package cn.lili.modules.goods.service;

import cn.lili.modules.goods.entity.dos.Brand;
import cn.lili.modules.goods.entity.dto.BrandPageDTO;
import cn.lili.modules.goods.entity.vos.BrandVO;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;
import java.util.List;

/**
 * 商品品牌业务层
 *
 * @author pikachu
 * @since 2020-02-18 16:18:56
 */
public interface BrandService {

    /**
     * 根据ID获取品牌
     *
     * @param id 品牌ID
     * @return 品牌信息
     */
    Brand getById(String id);

    /**
     * 根据ID集合批量查询品牌
     *
     * @param ids 品牌ID集合
     * @return 品牌列表
     */
    List<Brand> listByIds(Collection<String> ids);

    /**
     * 根据条件分页获取品牌列表
     *
     * @param page 条件参数
     * @return 品牌列表
     */
    IPage<Brand> getBrandsByPage(BrandPageDTO page);

    /**
     * 删除品牌
     *
     * @param ids 品牌id
     */
    void deleteBrands(List<String> ids);

    /**
     * 添加品牌
     *
     * @param brandVO 品牌信息
     * @return 添加结果
     */
    boolean addBrand(BrandVO brandVO);

    /**
     * 更新品牌
     *
     * @param brandVO 品牌信息
     * @return 更新结果
     */
    boolean updateBrand(BrandVO brandVO);

    /**
     * 更新品牌是否可用
     *
     * @param brandId 品牌ID
     * @param disable 是否不可用
     * @return 更新结果
     */
    boolean brandDisable(String brandId, boolean disable);

    /**
     * 获取未删除的品牌列表
     *
     * @return 品牌列表
     */
    List<Brand> listNotDeleted();

}
