package cn.lili.modules.goods.serviceimpl;

import cn.lili.modules.goods.entity.dos.Category;
import cn.lili.modules.goods.entity.dos.GoodsUnit;
import cn.lili.modules.goods.entity.vos.CategoryBrandVO;
import cn.lili.modules.goods.entity.vos.StoreGoodsLabelVO;
import cn.lili.modules.goods.service.CategoryBrandService;
import cn.lili.modules.goods.service.CategoryService;
import cn.lili.modules.goods.service.GoodsUnitService;
import cn.lili.modules.goods.service.StoreGoodsLabelService;
import cn.lili.modules.store.entity.vos.FreightTemplateVO;
import cn.lili.modules.store.service.FreightTemplateService;

import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * 商品批量导入v2 单批次查询缓存上下文。
 * <p>
 * 生命周期仅限单次 {@code importGoods} 请求，按需懒加载并缓存本店运费模板、平台计量单位、
 * 本店店铺分类以及已访问过的平台分类与分类品牌列表，避免逐商品校验与 DTO 组装重复查库。
 * </p>
 *
 * @author Bulbasaur
 * @since 2026-12-01
 */
class GoodsImportV2LookupContext {

    /** 当前登录商家店铺ID，非商家上下文时为 null */
    private final String storeId;

    /** 商品分类服务 */
    private final CategoryService categoryService;

    /** 分类品牌关联服务 */
    private final CategoryBrandService categoryBrandService;

    /** 运费模板服务 */
    private final FreightTemplateService freightTemplateService;

    /** 商品计量单位服务 */
    private final GoodsUnitService goodsUnitService;

    /** 店铺商品分类服务 */
    private final StoreGoodsLabelService storeGoodsLabelService;

    /** 平台分类按ID记忆化缓存（包含未命中的 null 值） */
    private final Map<String, Category> categoryCache = new HashMap<>();

    /** 分类绑定品牌列表按分类ID记忆化缓存 */
    private final Map<String, List<CategoryBrandVO>> categoryBrandCache = new HashMap<>();

    /** 当前店铺运费模板缓存 */
    private List<FreightTemplateVO> freightTemplates;

    /** 平台计量单位缓存 */
    private List<GoodsUnit> goodsUnits;

    /** 当前店铺商品分类缓存 */
    private List<StoreGoodsLabelVO> storeLabels;

    /**
     * 构造单批次导入查询上下文。
     *
     * @param storeId                当前商家店铺ID
     * @param categoryService        商品分类服务
     * @param categoryBrandService   分类品牌关联服务
     * @param freightTemplateService 运费模板服务
     * @param goodsUnitService       商品计量单位服务
     * @param storeGoodsLabelService 店铺商品分类服务
     */
    GoodsImportV2LookupContext(String storeId,
                               CategoryService categoryService,
                               CategoryBrandService categoryBrandService,
                               FreightTemplateService freightTemplateService,
                               GoodsUnitService goodsUnitService,
                               StoreGoodsLabelService storeGoodsLabelService) {
        this.storeId = storeId;
        this.categoryService = categoryService;
        this.categoryBrandService = categoryBrandService;
        this.freightTemplateService = freightTemplateService;
        this.goodsUnitService = goodsUnitService;
        this.storeGoodsLabelService = storeGoodsLabelService;
    }

    /**
     * 获取当前商家店铺ID。
     *
     * @return 店铺ID，非商家时返回 null
     */
    String getStoreId() {
        return storeId;
    }

    /**
     * 按分类ID查询平台分类并做批次内缓存（不存在时亦缓存 null）。
     *
     * @param categoryId 分类ID
     * @return 平台分类实体，不存在时返回 null
     */
    Category getCategoryById(String categoryId) {
        if (categoryId == null) {
            return null;
        }
        if (categoryCache.containsKey(categoryId)) {
            return categoryCache.get(categoryId);
        }
        Category category = categoryService.getCategoryById(categoryId);
        categoryCache.put(categoryId, category);
        return category;
    }

    /**
     * 按分类ID查询绑定品牌列表并做批次内缓存。
     *
     * @param categoryId 分类ID
     * @return 分类品牌列表
     */
    List<CategoryBrandVO> getCategoryBrandList(String categoryId) {
        return categoryBrandCache.computeIfAbsent(categoryId, id -> {
            List<CategoryBrandVO> list = categoryBrandService.getCategoryBrandList(id);
            return list == null ? Collections.emptyList() : list;
        });
    }

    /**
     * 获取当前店铺运费模板列表（单批次最多查询一次）。
     *
     * @return 运费模板列表
     */
    List<FreightTemplateVO> getFreightTemplates() {
        if (freightTemplates == null) {
            List<FreightTemplateVO> list = freightTemplateService.getFreightTemplateList(storeId);
            freightTemplates = list == null ? Collections.emptyList() : list;
        }
        return freightTemplates;
    }

    /**
     * 获取平台计量单位列表（单批次最多查询一次）。
     *
     * @return 计量单位列表
     */
    List<GoodsUnit> getGoodsUnits() {
        if (goodsUnits == null) {
            List<GoodsUnit> list = goodsUnitService.list();
            goodsUnits = list == null ? Collections.emptyList() : list;
        }
        return goodsUnits;
    }

    /**
     * 获取当前店铺商品分类列表（单批次最多查询一次）。
     *
     * @return 店铺商品分类列表
     */
    List<StoreGoodsLabelVO> getStoreLabels() {
        if (storeLabels == null) {
            List<StoreGoodsLabelVO> list = storeGoodsLabelService.listByStoreId(storeId);
            storeLabels = list == null ? Collections.emptyList() : list;
        }
        return storeLabels;
    }

}
