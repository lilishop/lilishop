package cn.lili.modules.page.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.common.utils.BeanUtil;
import cn.lili.modules.page.entity.dos.Article;
import cn.lili.modules.page.entity.dto.ArticleSearchParams;
import cn.lili.modules.page.entity.enums.ArticleEnum;
import cn.lili.modules.page.entity.vos.ArticleVO;
import cn.lili.modules.page.mapper.ArticleMapper;
import cn.lili.modules.page.service.ArticleService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.StringUtils;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.List;

/**
 * 文章业务层实现
 *
 * @author Chopper
 * @since 2020/11/18 11:40 上午
 */
@Service
@RequiredArgsConstructor
public class ArticleServiceImpl implements ArticleService {

    /** 文章存储层 */
    private final ArticleMapper articleMapper;

    @Override
    public Article getById(String id) {
        return articleMapper.selectById(id);
    }

    @Override
    public boolean save(Article entity) {
        //过滤文章敏感词
        entity.setTitle(SensitiveWordsHelper.filter(SensitiveFilterScene.ARTICLE, entity.getTitle()));
        entity.setContent(SensitiveWordsHelper.filter(SensitiveFilterScene.ARTICLE, entity.getContent()));
        return articleMapper.insert(entity) > 0;
    }

    @Override
    public long countByCategoryId(String categoryId) {
        Long count = articleMapper.selectCount(new LambdaQueryWrapper<Article>().eq(Article::getCategoryId, categoryId));
        return count == null ? 0L : count;
    }

    @Override
    public IPage<ArticleVO> managerArticlePage(ArticleSearchParams articleSearchParams) {
        articleSearchParams.setSort("a.sort");
        return articleMapper.getArticleList(PageUtil.initPage(articleSearchParams), articleSearchParams.queryWrapper());
    }

    @Override
    public IPage<ArticleVO> articlePage(ArticleSearchParams articleSearchParams) {
        articleSearchParams.setSort("a.sort");
        QueryWrapper queryWrapper = articleSearchParams.queryWrapper();
        queryWrapper.eq("open_status", true);
        return articleMapper.getArticleList(PageUtil.initPage(articleSearchParams), queryWrapper);
    }

    @Override
    public List<Article> list(String categoryId) {
        QueryWrapper<Article> queryWrapper = Wrappers.query();
        queryWrapper.eq(StringUtils.isNotBlank(categoryId), "category_id", categoryId);
        return articleMapper.selectList(queryWrapper);
    }

    @Override
    public Article updateArticle(Article article) {
        //过滤文章敏感词
        article.setTitle(SensitiveWordsHelper.filter(SensitiveFilterScene.ARTICLE, article.getTitle()));
        article.setContent(SensitiveWordsHelper.filter(SensitiveFilterScene.ARTICLE, article.getContent()));
        Article oldArticle = articleMapper.selectById(article.getId());
        BeanUtil.copyProperties(article, oldArticle);
        articleMapper.updateById(oldArticle);
        return oldArticle;
    }

    @Override
    public void customRemove(String id) {
        //判断是否为默认文章
        if (articleMapper.selectById(id).getType().equals(ArticleEnum.OTHER.name())) {
            articleMapper.deleteById(id);
        } else {
            throw new ServiceException(ResultCode.ARTICLE_NO_DELETION);
        }
    }

    @Override
    public Article customGet(String id) {
        return articleMapper.selectById(id);
    }

    @Override
    public Article customGetByType(String type) {
        if (!CharSequenceUtil.equals(type, ArticleEnum.OTHER.name())) {
            return articleMapper.selectOne(new LambdaQueryWrapper<Article>().eq(Article::getType, type), false);
        }
        return null;
    }

    @Override
    public Boolean updateArticleStatus(String id, boolean status) {
        Article article = articleMapper.selectById(id);
        article.setOpenStatus(status);
        return articleMapper.updateById(article) > 0;
    }

    @Override
    public Article updateArticleType(Article article) {
        Article oldArticle = articleMapper.selectById(article.getId());
        BeanUtil.copyProperties(article, oldArticle);
        articleMapper.updateById(oldArticle);
        return oldArticle;
    }
}
