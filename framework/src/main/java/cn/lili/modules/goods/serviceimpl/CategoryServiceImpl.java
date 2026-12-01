package cn.lili.modules.goods.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.event.TransactionCommitSendMQEvent;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.modules.goods.entity.dos.Category;
import cn.lili.modules.goods.entity.dto.CategorySearchParams;
import cn.lili.modules.goods.entity.vos.CategoryVO;
import cn.lili.modules.goods.mapper.CategoryMapper;
import cn.lili.modules.goods.service.CategoryBrandService;
import cn.lili.modules.goods.service.CategoryParameterService;
import cn.lili.modules.goods.service.CategoryService;
import cn.lili.modules.goods.service.CategorySpecificationService;
import cn.lili.rocketmq.tags.GoodsTagsEnum;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.cache.annotation.CacheConfig;
import org.springframework.cache.annotation.CacheEvict;
import org.springframework.cache.annotation.Cacheable;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

/**
 * 商品分类业务层实现
 *
 * @author pikachu
 * @since 2020-02-23 15:18:56
 */
@Service
@CacheConfig(cacheNames = "{CATEGORY}")
@RequiredArgsConstructor
public class CategoryServiceImpl implements CategoryService {

    /** 商品分类数据访问 */
    private final CategoryMapper categoryMapper;

    /** 缓存服务 */
    private final Cache cache;

    /** 分类品牌关联服务 */
    private final CategoryBrandService categoryBrandService;

    /** 分类参数关联服务 */
    private final CategoryParameterService categoryParameterService;

    /** 分类规格关联服务 */
    private final CategorySpecificationService categorySpecificationService;

    /** 领域事件发布器 */
    private final ApplicationEventPublisher applicationEventPublisher;

    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    @Override
    public Category getById(String id) {
        return categoryMapper.selectById(id);
    }

    @Override
    public List<Category> listByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return Collections.emptyList();
        }
        return categoryMapper.selectList(Wrappers.<Category>lambdaQuery().in(Category::getId, ids));
    }

    @Override
    public List<Category> dbList(String parentId) {
        return categoryMapper.selectList(Wrappers.<Category>lambdaQuery().eq(Category::getParentId, parentId));
    }

    @Override
    @Cacheable(key = "#id")
    public Category getCategoryById(String id) {
        return this.getById(id);
    }

    @Override
    public List<Category> listByIdsOrderByLevel(List<String> ids) {
        return categoryMapper.selectList(Wrappers.<Category>lambdaQuery()
                .in(Category::getId, ids)
                .orderByAsc(Category::getLevel));
    }

    @Override
    public List<Map<String, Object>> listMapsByIdsOrderByLevel(List<String> ids, String columns) {
        QueryWrapper<Category> queryWrapper = new QueryWrapper<>();
        queryWrapper.select(columns);
        queryWrapper.in("id", ids).orderByAsc("level");
        return categoryMapper.selectMaps(queryWrapper);
    }

    @Override
    @SuppressWarnings("unchecked")
    public List<CategoryVO> categoryTree() {
        List<CategoryVO> categoryVOList = (List<CategoryVO>) cache.get(CachePrefix.CATEGORY.getPrefix());
        if (categoryVOList != null) {
            return categoryVOList;
        }

        // 获取全部分类
        List<Category> list = categoryMapper.selectList(Wrappers.<Category>lambdaQuery()
                .eq(Category::getDeleteFlag, false));

        // 构造分类树
        categoryVOList = new ArrayList<>();
        for (Category category : list) {
            if ("0".equals(category.getParentId())) {
                CategoryVO categoryVO = new CategoryVO(category);
                categoryVO.setChildren(findChildren(list, categoryVO));
                categoryVOList.add(categoryVO);
            }
        }
        categoryVOList.sort(Comparator.comparing(Category::getSortOrder));
        if (!categoryVOList.isEmpty()) {
            cache.put(CachePrefix.CATEGORY.getPrefix(), categoryVOList);
            cache.put(CachePrefix.CATEGORY_ARRAY.getPrefix(), list);
        }
        return categoryVOList;
    }

    @Override
    public List<CategoryVO> getStoreCategory(String[] categories) {
        List<String> arr = Arrays.asList(categories.clone());
        return categoryTree().stream()
                .filter(item -> arr.contains(item.getId())).collect(Collectors.toList());
    }

    @Override
    public List<Category> firstCategory() {
        return categoryMapper.selectList(Wrappers.<Category>lambdaQuery().eq(Category::getLevel, 0));
    }

    @Override
    public List<CategoryVO> listAllChildren(String parentId) {
        if ("0".equals(parentId)) {
            return categoryTree();
        }
        // 递归查找指定 parentId 节点并返回其子分类列表
        List<CategoryVO> topCatList = categoryTree();
        List<CategoryVO> children = getChildren(parentId, topCatList);
        return children != null ? children : new ArrayList<>();
    }

    @Override
    public List<CategoryVO> listAllChildren(CategorySearchParams categorySearchParams) {
        // 获取全部分类
        List<Category> list = categoryMapper.selectList(categorySearchParams.queryWrapper());

        // 构造分类树
        List<CategoryVO> categoryVOList = new ArrayList<>();
        for (Category category : list) {
            if ("0".equals(category.getParentId())) {
                CategoryVO categoryVO = new CategoryVO(category);
                categoryVO.setChildren(findChildren(list, categoryVO));
                categoryVOList.add(categoryVO);
            }
        }
        categoryVOList.sort(Comparator.comparing(Category::getSortOrder));
        return categoryVOList;
    }

    @Override
    @SuppressWarnings("unchecked")
    public List<String> getCategoryNameByIds(List<String> ids) {
        List<String> categoryName = new ArrayList<>();
        List<Category> categoryVOList = (List<Category>) cache.get(CachePrefix.CATEGORY_ARRAY.getPrefix());
        // 如果缓存中为空，则重新获取缓存
        if (categoryVOList == null) {
            categoryTree();
            categoryVOList = (List<Category>) cache.get(CachePrefix.CATEGORY_ARRAY.getPrefix());
        }
        // 还为空的话，直接返回
        if (categoryVOList == null) {
            return new ArrayList<>();
        }
        // 循环顶级分类
        for (Category category : categoryVOList) {
            // 循环查询的id匹配
            for (String id : ids) {
                if (category.getId().equals(id)) {
                    // 写入商品分类
                    categoryName.add(category.getName());
                }
            }
        }
        return categoryName;
    }

    @Override
    public List<String> getCategoryNamesByPath(String categoryPath) {
        if (CharSequenceUtil.isBlank(categoryPath)) {
            return Collections.emptyList();
        }
        List<String> ids = Arrays.stream(categoryPath.split(","))
                .map(String::trim)
                .filter(CharSequenceUtil::isNotEmpty)
                .collect(Collectors.toList());
        if (ids.isEmpty()) {
            return Collections.emptyList();
        }
        return listByIdsOrderByLevel(ids).stream()
                .map(Category::getName)
                .collect(Collectors.toList());
    }

    @Override
    public List<Category> findByAllBySortOrder(Category category) {
        LambdaQueryWrapper<Category> queryWrapper = Wrappers.<Category>lambdaQuery()
                .eq(category.getLevel() != null, Category::getLevel, category.getLevel())
                .eq(CharSequenceUtil.isNotBlank(category.getName()), Category::getName, category.getName())
                .eq(category.getParentId() != null, Category::getParentId, category.getParentId())
                .ne(category.getId() != null, Category::getId, category.getId())
                .eq(Category::getDeleteFlag, false)
                .orderByAsc(Category::getSortOrder);
        return categoryMapper.selectList(queryWrapper);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveCategory(Category category) {
        // 过滤分类名称敏感词
        category.setName(SensitiveWordsHelper.filter(SensitiveFilterScene.GOODS, category.getName()));
        // 判断分类佣金是否正确
        if (category.getCommissionRate() < 0) {
            throw new ServiceException(ResultCode.CATEGORY_COMMISSION_RATE_ERROR);
        }
        // 子分类与父分类的状态一致
        if (category.getParentId() != null && !"0".equals(category.getParentId())) {
            Category parentCategory = this.getById(category.getParentId());
            category.setDeleteFlag(parentCategory.getDeleteFlag());
        }
        categoryMapper.insert(category);
        removeCache();
        return true;
    }

    @Override
    @CacheEvict(key = "#category.id")
    @Transactional(rollbackFor = Exception.class)
    public void updateCategory(Category category) {
        // 过滤分类名称敏感词
        category.setName(SensitiveWordsHelper.filter(SensitiveFilterScene.GOODS, category.getName()));
        // 判断分类佣金是否正确
        if (category.getCommissionRate() < 0) {
            throw new ServiceException(ResultCode.CATEGORY_COMMISSION_RATE_ERROR);
        }
        // 判断父分类与子分类的状态是否一致
        if (category.getParentId() != null && !"0".equals(category.getParentId())) {
            Category parentCategory = this.getById(category.getParentId());
            if (!parentCategory.getDeleteFlag().equals(category.getDeleteFlag())) {
                throw new ServiceException(ResultCode.CATEGORY_DELETE_FLAG_ERROR);
            }
        }
        categoryMapper.update(category, Wrappers.<Category>lambdaUpdate().eq(Category::getId, category.getId()));
        removeCache();
        applicationEventPublisher.publishEvent(new TransactionCommitSendMQEvent("同步商品分类名称",
                messageTopicProperties.getGoodsTopic(), GoodsTagsEnum.CATEGORY_GOODS_NAME.name(), category.getId()));
    }

    @Override
    @CacheEvict(key = "#id")
    @Transactional(rollbackFor = Exception.class)
    public void delete(String id) {
        categoryMapper.deleteById(id);
        removeCache();
        // 删除关联关系
        categoryBrandService.deleteByCategoryId(id);
        categoryParameterService.deleteByCategoryId(id);
        categorySpecificationService.deleteByCategoryId(id);
    }

    @Override
    @CacheEvict(key = "#categoryId")
    @Transactional(rollbackFor = Exception.class)
    public void updateCategoryStatus(String categoryId, Boolean enableOperations) {
        // 禁用子分类
        CategoryVO categoryVO = new CategoryVO(this.getById(categoryId));
        List<String> ids = new ArrayList<>();
        ids.add(categoryVO.getId());
        this.findAllChild(categoryVO);
        this.findAllChildIds(categoryVO, ids);
        LambdaUpdateWrapper<Category> updateWrapper = Wrappers.<Category>lambdaUpdate()
                .in(Category::getId, ids)
                .set(Category::getDeleteFlag, enableOperations);
        categoryMapper.update(null, updateWrapper);
        removeCache();
    }

    /**
     * 递归树形VO
     *
     * @param categories 分类列表
     * @param categoryVO 分类VO
     * @return 分类VO列表
     */
    private List<CategoryVO> findChildren(List<Category> categories, CategoryVO categoryVO) {
        List<CategoryVO> children = new ArrayList<>();
        categories.forEach(item -> {
            if (item.getParentId().equals(categoryVO.getId())) {
                CategoryVO temp = new CategoryVO(item);
                temp.setChildren(findChildren(categories, temp));
                children.add(temp);
            }
        });
        return children;
    }

    /**
     * 条件查询分类
     *
     * @param category 分类VO
     */
    private void findAllChild(CategoryVO category) {
        List<Category> categories = categoryMapper.selectList(Wrappers.<Category>lambdaQuery()
                .eq(Category::getParentId, category.getId()));
        List<CategoryVO> categoryVOList = new ArrayList<>();
        for (Category category1 : categories) {
            categoryVOList.add(new CategoryVO(category1));
        }
        category.setChildren(categoryVOList);
        if (!categoryVOList.isEmpty()) {
            categoryVOList.forEach(this::findAllChild);
        }
    }

    /**
     * 获取所有的子分类ID
     *
     * @param category 分类
     * @param ids      ID列表
     */
    private void findAllChildIds(CategoryVO category, List<String> ids) {
        if (category.getChildren() != null && !category.getChildren().isEmpty()) {
            for (CategoryVO child : category.getChildren()) {
                ids.add(child.getId());
                this.findAllChildIds(child, ids);
            }
        }
    }

    /**
     * 递归在分类树中查找指定父ID的子分类列表
     *
     * @param parentId       父ID（目标分类ID）
     * @param categoryVOList 当前层级分类列表
     * @return 目标分类的子分类列表；若未找到匹配节点则返回 null
     */
    private List<CategoryVO> getChildren(String parentId, List<CategoryVO> categoryVOList) {
        if (categoryVOList == null || categoryVOList.isEmpty()) {
            return null;
        }
        for (CategoryVO item : categoryVOList) {
            if (item.getId().equals(parentId)) {
                return item.getChildren() != null ? item.getChildren() : new ArrayList<>();
            }
            if (item.getChildren() != null && !item.getChildren().isEmpty()) {
                List<CategoryVO> children = getChildren(parentId, item.getChildren());
                if (children != null) {
                    return children;
                }
            }
        }
        return null;
    }

    /**
     * 清除缓存
     */
    private void removeCache() {
        cache.remove(CachePrefix.CATEGORY.getPrefix());
        cache.remove(CachePrefix.CATEGORY_ARRAY.getPrefix());
    }

}
