package cn.lili.modules.page.service;

import cn.lili.modules.page.entity.dos.ArticleCategory;
import cn.lili.modules.page.entity.vos.ArticleCategoryVO;

import java.util.List;

/**
 * 文章分类业务层
 *
 * @author pikachu
 * @since 2020-05-5 15:10:16
 */
public interface ArticleCategoryService {

    /**
     * 根据 ID 查询文章分类
     *
     * @param id 分类 ID
     * @return 文章分类，不存在时返回 null
     */
    ArticleCategory getById(String id);

    /**
     * 添加文章分类
     *
     * @param articleCategory 文章分类
     * @return 文章分类
     */
    ArticleCategory saveArticleCategory(ArticleCategory articleCategory);

    /**
     * 修改文章分类
     *
     * @param articleCategory 文章分类
     * @return 文章分类
     */
    ArticleCategory updateArticleCategory(ArticleCategory articleCategory);

    /**
     * 查询所有的分类，父子关系
     *
     * @return 查询所有的分类，父子关系
     */
    List<ArticleCategoryVO> allChildren();

    /**
     * 删除文章分类
     *
     * @param id 文章分类id
     * @return 删除结果
     */
    boolean deleteById(String id);
}
