package cn.lili.modules.goods.service;

/**
 * 商品分类规格业务层
 *
 * @author pikachu
 * @since 2020-02-26 16:18:56
 */
public interface CategorySpecificationService {

    /**
     * 通过分类ID删除关联规格
     *
     * @param categoryId 分类ID
     */
    void deleteByCategoryId(String categoryId);

}
