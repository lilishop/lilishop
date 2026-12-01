package cn.lili.modules.page.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.modules.page.entity.dos.ArticleCategory;
import cn.lili.modules.page.entity.enums.ArticleCategoryEnum;
import cn.lili.modules.page.entity.enums.ArticleEnum;
import cn.lili.modules.page.entity.vos.ArticleCategoryVO;
import cn.lili.modules.page.mapper.ArticleCategoryMapper;
import cn.lili.modules.page.service.ArticleCategoryService;
import cn.lili.modules.page.service.ArticleService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;

/**
 * 文章分类业务层实现
 *
 * @author pikachu
 * @since 2020-05-5 15:10:16
 */
@Service
@RequiredArgsConstructor
public class ArticleCategoryServiceImpl implements ArticleCategoryService {

    /** 顶级父分类ID */
    private static final String ROOT_PARENT_ID = "0";
    /** 最大分类等级 */
    private static final int MAX_LEVEL = 2;

    /** 文章分类存储层 */
    private final ArticleCategoryMapper articleCategoryMapper;
    /** 缓存服务 */
    private final Cache cache;
    /** 文章服务 */
    private final ArticleService articleService;

    @Override
    public ArticleCategory getById(String id) {
        return articleCategoryMapper.selectById(id);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ArticleCategory saveArticleCategory(ArticleCategory articleCategory) {
        //过滤文章分类名称敏感词
        articleCategory.setArticleCategoryName(SensitiveWordsHelper.filter(SensitiveFilterScene.ARTICLE, articleCategory.getArticleCategoryName()));
        //非顶级分类
        if (articleCategory.getParentId() != null && !ROOT_PARENT_ID.equals(articleCategory.getParentId())) {
            ArticleCategory parent = articleCategoryMapper.selectById(articleCategory.getParentId());
            if (parent == null) {
                throw new ServiceException(ResultCode.ARTICLE_CATEGORY_PARENT_NOT_EXIST);
            }
            if (articleCategory.getLevel() >= MAX_LEVEL) {
                throw new ServiceException(ResultCode.ARTICLE_CATEGORY_BEYOND_TWO);
            }
        }
        articleCategory.setType(ArticleCategoryEnum.OTHER.name());
        articleCategoryMapper.insert(articleCategory);
        //清除文章分类缓存
        this.clearCache();
        return articleCategory;
    }

    @Override
    public ArticleCategory updateArticleCategory(ArticleCategory articleCategory) {
        //过滤文章分类名称敏感词
        articleCategory.setArticleCategoryName(SensitiveWordsHelper.filter(SensitiveFilterScene.ARTICLE, articleCategory.getArticleCategoryName()));
        //非顶级分类校验是否存在
        if (!ROOT_PARENT_ID.equals(articleCategory.getParentId())) {
            ArticleCategory parent = articleCategoryMapper.selectById(articleCategory.getParentId());
            if (parent == null) {
                throw new ServiceException(ResultCode.ARTICLE_CATEGORY_PARENT_NOT_EXIST);
            }
            //替换catPath 根据path规则来匹配级别
            if (articleCategory.getLevel() >= MAX_LEVEL) {
                throw new ServiceException(ResultCode.ARTICLE_CATEGORY_BEYOND_TWO);
            }
        }
        //验证分类名称是否重复
        ArticleCategory category = articleCategoryMapper.selectOne(
                new LambdaQueryWrapper<ArticleCategory>().eq(ArticleCategory::getArticleCategoryName, articleCategory.getArticleCategoryName()), false);
        if (category != null && !category.getId().equals(articleCategory.getId())) {
            throw new ServiceException(ResultCode.ARTICLE_CATEGORY_NAME_EXIST);
        }
        if (articleCategoryMapper.updateById(articleCategory) > 0) {
            //清除文章分类
            this.clearCache();
            return category;
        }
        return null;
    }

    @Override
    public boolean deleteById(String id) {
        LambdaQueryWrapper<ArticleCategory> lambdaQueryWrapper = new LambdaQueryWrapper<>();
        lambdaQueryWrapper.eq(ArticleCategory::getParentId, id);

        //查看文章分类下是否有分类
        Long childCount = articleCategoryMapper.selectCount(lambdaQueryWrapper);
        if (childCount != null && childCount > 0) {
            throw new ServiceException(ResultCode.ARTICLE_CATEGORY_DELETE_ERROR);
        }

        //查看文章分类下是否有文章
        if (articleService.countByCategoryId(id) > 0) {
            throw new ServiceException(ResultCode.ARTICLE_CATEGORY_HAS_ARTICLE);
        }
        //判断是否为默认的分类
        if (!articleCategoryMapper.selectById(id).getType().equals(ArticleEnum.OTHER.name())) {
            throw new ServiceException(ResultCode.ARTICLE_CATEGORY_NO_DELETION);
        }

        //清除文章分类缓存
        this.clearCache();
        //删除文章分类
        return articleCategoryMapper.deleteById(id) > 0;
    }

    @Override
    @SuppressWarnings("unchecked")
    public List<ArticleCategoryVO> allChildren() {
        //从缓存取所有的分类
        Object all = cache.get(CachePrefix.ARTICLE_CATEGORY.getPrefix());
        List<ArticleCategoryVO> articleCategories;
        if (all == null) {
            //调用初始化分类缓存方法
            articleCategories = initCategory();
        } else {
            articleCategories = (List<ArticleCategoryVO>) all;
        }
        return articleCategories;
    }

    /**
     * 初始化所有文章分类
     *
     * @return 文章分类集合
     */
    private List<ArticleCategoryVO> initCategory() {
        List<ArticleCategory> articleCategories = articleCategoryMapper.selectList(null);
        List<ArticleCategoryVO> tree = new ArrayList<>();
        articleCategories.forEach(item -> {
            if (item.getLevel() == 0) {
                ArticleCategoryVO articleCategoryVO = new ArticleCategoryVO(item);
                initChild(articleCategoryVO, articleCategories);
                tree.add(articleCategoryVO);
            }
        });
        //对一级菜单排序
        tree.sort(Comparator.comparing(ArticleCategoryVO::getSort));
        cache.put(CachePrefix.ARTICLE_CATEGORY.getPrefix(), tree);
        return tree;
    }

    /**
     * 递归初始化子树
     * 父分类 ID 为空的历史记录不匹配任何父节点；顶级分类仍按层级规则保留。
     *
     * @param tree              树结构
     * @param articleCategories 数据库对象集合
     */
    private void initChild(ArticleCategoryVO tree, List<ArticleCategory> articleCategories) {
        if (articleCategories == null) {
            return;
        }
        articleCategories.stream()
                .filter(item -> tree.getId() != null && tree.getId().equals(item.getParentId()))
                .forEach(child -> {
                    ArticleCategoryVO childTree = new ArticleCategoryVO(child);
                    initChild(childTree, articleCategories);
                    tree.getChildren().add(childTree);
                });
    }

    /**
     * 清除缓存中的文章分类
     */
    private void clearCache() {
        cache.remove(CachePrefix.ARTICLE_CATEGORY.getPrefix());
    }
}
