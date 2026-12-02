package cn.lili.modules.promotion.serviceimpl;

import java.math.BigDecimal;
import cn.hutool.core.convert.Convert;
import cn.lili.cache.Cache;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.modules.promotion.support.SingleReductionSupport;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.promotion.support.SkuPromotionQuerySupport;
import cn.lili.modules.promotion.support.SeckillApplySalesSupport;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.search.PromotionGoodsSearchParams;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.mapper.PromotionGoodsMapper;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.promotion.tools.PromotionTools;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import cn.lili.modules.search.service.GoodsIndexService;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import cn.lili.mybatis.util.PageUtil;
import com.alibaba.fastjson2.JSON;
import com.alibaba.fastjson2.JSONObject;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.*;
import java.util.stream.Collectors;

/**
 * 促销商品业务层实现
 * 秒杀申请销量通过独立支持类回写，不反向依赖秒杀申请业务服务。
 *
 * @author Chopper
 * @since 2021/3/18 9:22 上午
 */
@Service
@RequiredArgsConstructor
public class PromotionGoodsServiceImpl implements PromotionGoodsService {

    private static final String SKU_ID_COLUMN = "sku_id";

    /** 促销商品持久层 */
    private final PromotionGoodsMapper promotionGoodsMapper;

    /** 秒杀申请销量回写支撑组件 */
    private final SeckillApplySalesSupport seckillApplySales;

    /** 商品规格促销查询支撑组件 */
    private final SkuPromotionQuerySupport skuPromotionQueries;

    /** 商品检索索引服务 */
    private final GoodsIndexService goodsIndexService;

    /** 缓存服务 */
    private final Cache cache;

    @Override
    public boolean save(PromotionGoods entity) {
        return promotionGoodsMapper.insert(entity) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveBatch(Collection<PromotionGoods> entities) {
        if (entities == null || entities.isEmpty()) {
            return true;
        }
        for (PromotionGoods entity : entities) {
            promotionGoodsMapper.insert(entity);
        }
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveOrUpdateBatch(Collection<PromotionGoods> entities) {
        if (entities == null || entities.isEmpty()) {
            return true;
        }
        for (PromotionGoods entity : entities) {
            if (entity.getId() == null || entity.getId().isBlank() || promotionGoodsMapper.selectById(entity.getId()) == null) {
                promotionGoodsMapper.insert(entity);
            } else {
                promotionGoodsMapper.updateById(entity);
            }
        }
        return true;
    }

    @Override
    public boolean update(Wrapper<PromotionGoods> updateWrapper) {
        return promotionGoodsMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public List<PromotionGoods> findSkuValidPromotion(String skuId, String storeIds) {
        return skuPromotionQueries.findSkuValidPromotion(skuId, storeIds);
    }

    @Override
    public List<PromotionGoods> findSkuValidPromotions(List<String> skuIds) {
        QueryWrapper<PromotionGoods> queryWrapper = new QueryWrapper<>();

        queryWrapper.and(i -> i.or(j -> j.in(SKU_ID_COLUMN, skuIds))
                .or(n -> n.eq("scope_type", PromotionsScopeTypeEnum.ALL.name()))
                .or(n -> n.and(k -> k.eq("scope_type", PromotionsScopeTypeEnum.PORTION_GOODS_CATEGORY.name()))));
        queryWrapper.and(i -> i.or(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.START)).or(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.NEW)));
        return promotionGoodsMapper.selectList(queryWrapper);
    }

    @Override
    public Page<PromotionGoods> pageFindAll(PromotionGoodsSearchParams searchParams, PageVO pageVo) {
        return promotionGoodsMapper.selectPage(PageUtil.initPage(pageVo), searchParams.queryWrapper());
    }

    @Override
    public List<PromotionGoods> listFindAll(PromotionGoodsSearchParams searchParams) {
        return promotionGoodsMapper.selectList(searchParams.queryWrapper());
    }

    @Override
    public PromotionGoods getPromotionsGoods(PromotionGoodsSearchParams searchParams) {
        List<PromotionGoods> list = promotionGoodsMapper.selectList(searchParams.queryWrapper());
        return list == null || list.isEmpty() ? null : list.get(0);
    }

    @Override
    public PromotionGoods getValidPromotionsGoods(String skuId, List<String> promotionTypes) {
        QueryWrapper<PromotionGoods> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq(SKU_ID_COLUMN, skuId);
        queryWrapper.in("promotion_type", promotionTypes);
        queryWrapper.and(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.START));
        List<PromotionGoods> list = promotionGoodsMapper.selectList(queryWrapper);
        return list == null || list.isEmpty() ? null : list.get(0);
    }

    @Override
    public BigDecimal getValidPromotionsGoodsPrice(String skuId, List<String> promotionTypes) {
        return skuPromotionQueries.getValidPromotionsGoodsPrice(skuId, promotionTypes);
    }

    @Override
    public Integer findInnerOverlapPromotionGoods(String promotionType, String skuId, Date startTime, Date endTime, String promotionId) {
        if (promotionId != null) {
            return promotionGoodsMapper.selectInnerOverlapPromotionGoodsWithout(promotionType, skuId, startTime, endTime, promotionId);
        } else {
            return promotionGoodsMapper.selectInnerOverlapPromotionGoods(promotionType, skuId, startTime, endTime);
        }
    }

    /**
     * 获取促销活动商品库存
     *
     * @param typeEnum    促销商品类型
     * @param promotionId 促销活动id
     * @param skuId       商品skuId
     * @return 促销活动商品库存
     */
    @Override
    public Integer getPromotionGoodsStock(PromotionTypeEnum typeEnum, String promotionId, String skuId) {
        String promotionStockKey = PromotionGoodsService.getPromotionGoodsStockCacheKey(typeEnum, promotionId, skuId);
        Object promotionGoodsStock = cache.get(promotionStockKey);

        //库存如果不为空，则直接返回
        if (promotionGoodsStock != null) {
            return Convert.toInt(promotionGoodsStock);
        }
        //如果为空
        else {
            //获取促销商品，如果不存在促销商品，则返回0
            PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
            searchParams.setPromotionType(typeEnum.name());
            searchParams.setPromotionId(promotionId);
            searchParams.setSkuId(skuId);
            PromotionGoods promotionGoods = this.getPromotionsGoods(searchParams);
            if (promotionGoods == null) {
                return 0;
            }
            //否则写入新的促销商品库存
            cache.put(promotionStockKey, promotionGoods.getQuantity());
            return promotionGoods.getQuantity();
        }
    }

    @Override
    public List<Integer> getPromotionGoodsStock(PromotionTypeEnum typeEnum, String promotionId, List<String> skuId) {
        PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
        searchParams.setPromotionType(typeEnum.name());
        searchParams.setPromotionId(promotionId);
        searchParams.setSkuIds(skuId);
        //获取促销商品，如果不存在促销商品，则返回0
        List<PromotionGoods> promotionGoods = this.listFindAll(searchParams);
        //接收数据
        List<Integer> result = new ArrayList<>(skuId.size());
        for (String sid : skuId) {
            Integer stock = null;
            for (PromotionGoods pg : promotionGoods) {
                if (sid.equals(pg.getSkuId())) {
                    stock = pg.getQuantity();
                }
            }
            //如果促销商品不存在，给一个默认值
            if (stock == null) {
                stock = 0;
            }
            result.add(stock);
        }
        return result;
    }

    /**
     * 更新促销活动商品库存
     * 秒杀申请存在时同步覆盖累计销量，申请销量和促销库存数据库写入沿用本方法事务。
     * 库存缓存仍在数据库更新后写入，不作为数据库事务的一部分。
     *
     * @param promotionGoodsList 更新促销活动商品信息
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updatePromotionGoodsStock(List<PromotionGoods> promotionGoodsList) {
        for (PromotionGoods promotionGoods : promotionGoodsList) {
            String promotionStockKey = PromotionGoodsService.getPromotionGoodsStockCacheKey(PromotionTypeEnum.valueOf(promotionGoods.getPromotionType()), promotionGoods.getPromotionId(), promotionGoods.getSkuId());
            if (promotionGoods.getPromotionType().equals(PromotionTypeEnum.SECKILL.name())) {
                seckillApplySales.updateSaleNumIfPresent(promotionGoods.getPromotionId(),
                        promotionGoods.getSkuId(), promotionGoods.getNum());
            }

            LambdaUpdateWrapper<PromotionGoods> updateWrapper = new LambdaUpdateWrapper<>();
            updateWrapper.eq(PromotionGoods::getPromotionType, promotionGoods.getPromotionType()).eq(PromotionGoods::getPromotionId, promotionGoods.getPromotionId()).eq(PromotionGoods::getSkuId, promotionGoods.getSkuId());
            updateWrapper.set(PromotionGoods::getQuantity, promotionGoods.getQuantity()).set(PromotionGoods::getNum, promotionGoods.getNum());

            this.update(updateWrapper);
            cache.put(promotionStockKey, promotionGoods.getQuantity());
        }
    }

    @Override
    @SystemLogPoint(description = "更新促销活动商品库存", customerLog = "'操作的skuId:['+#skuId+']，修改后的库存:['+#quantity+']'")
    public void updatePromotionGoodsStock(String skuId, Integer quantity) {
        LambdaQueryWrapper<PromotionGoods> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.notIn(PromotionGoods::getPromotionType, Arrays.stream(PromotionTypeEnum.haveIndependanceStockPromotion).map(Enum::name).collect(Collectors.toList()));
        queryWrapper.eq(PromotionGoods::getSkuId, skuId);
        promotionGoodsMapper.selectList(queryWrapper).forEach(promotionGoods -> {
            String promotionStockKey = PromotionGoodsService.getPromotionGoodsStockCacheKey(PromotionTypeEnum.valueOf(promotionGoods.getPromotionType()), promotionGoods.getPromotionId(), promotionGoods.getSkuId());
            cache.remove(promotionStockKey);
        });
        LambdaUpdateWrapper<PromotionGoods> updateWrapper = new LambdaUpdateWrapper<>();
        updateWrapper.notIn(PromotionGoods::getPromotionType, Arrays.stream(PromotionTypeEnum.haveIndependanceStockPromotion).map(Enum::name).collect(Collectors.toList()));
        updateWrapper.eq(PromotionGoods::getSkuId, skuId);
        updateWrapper.set(PromotionGoods::getQuantity, quantity);
        this.update(updateWrapper);
    }

    @Override
    public void updatePromotionGoodsByPromotions(PromotionGoods promotionGoods) {
        LambdaQueryWrapper<PromotionGoods> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(PromotionGoods::getPromotionId, promotionGoods.getPromotionId());
        promotionGoodsMapper.delete(queryWrapper);
        this.save(promotionGoods);
    }

    @Override
    @SystemLogPoint(description = "删除促销商品", customerLog = "'删除的skuId:['+#skuIds+']，促销活动ID:['+#promotionId+']'")
    public void deletePromotionGoods(String promotionId, List<String> skuIds) {
        LambdaQueryWrapper<PromotionGoods> queryWrapper = new LambdaQueryWrapper<PromotionGoods>()
                .eq(PromotionGoods::getPromotionId, promotionId).in(PromotionGoods::getSkuId, skuIds);
        promotionGoodsMapper.delete(queryWrapper);
    }

    @Override
    public void deletePromotionGoods(List<String> promotionIds) {
        LambdaQueryWrapper<PromotionGoods> queryWrapper = new LambdaQueryWrapper<PromotionGoods>().in(PromotionGoods::getPromotionId, promotionIds);
        promotionGoodsMapper.delete(queryWrapper);
    }

    @Override
    public void deletePromotionGoodsByGoods(List<String> goodsIds) {
        LambdaQueryWrapper<PromotionGoods> queryWrapper = new LambdaQueryWrapper<PromotionGoods>().in(PromotionGoods::getGoodsId, goodsIds);
        promotionGoodsMapper.delete(queryWrapper);
    }

    @Override
    public void deletePromotionGoods(PromotionGoodsSearchParams searchParams) {
        promotionGoodsMapper.delete(searchParams.queryWrapper());
    }

    @Override
    public Map<String, Object> getCurrentGoodsPromotion(GoodsSku dataSku, String cartType) {
        Map<String, Object> promotionMap;
        GoodsIndex goodsIndex = goodsIndexService.findById(dataSku.getId());
        if (goodsIndex == null) {
            goodsIndex = goodsIndexService.buildGoodsIndex(dataSku);
        }
        if (goodsIndex.getPromotionMap() != null && !goodsIndex.getPromotionMap().isEmpty()) {
            promotionMap = new HashMap<>(goodsIndex.getPromotionMap());
            promotionMap.keySet().removeIf(key -> PromotionTypeEnum.isRetired(key.split("-", 2)[0]));
            if (SingleReductionSupport.findActivity(dataSku, promotionMap) == null) {
                promotionMap.keySet().removeIf(key -> key.startsWith(PromotionTypeEnum.SINGLE_REDUCTION.name() + "-"));
            }
            applyBestSkuPromotionPrice(dataSku, promotionMap, cartType);
        } else {
            promotionMap = null;
            dataSku.setPromotionFlag(false);
            dataSku.setPromotionPrice(null);
        }
        return promotionMap;
    }

    /**
     * 从促销映射中选取最优 SKU 活动价（秒杀/拼团/单品立减），单品立减按当前售价实时计算
     */
    private void applyBestSkuPromotionPrice(GoodsSku dataSku, Map<String, Object> promotionMap, String cartType) {
        boolean ordinary = CartTypeEnum.CART.name().equals(cartType) || CartTypeEnum.BUY_NOW.name().equals(cartType)
                || CartTypeEnum.VIRTUAL.name().equals(cartType);
        BigDecimal bestPrice = ordinary ? SingleReductionSupport.price(dataSku, promotionMap) : null;
        for (Map.Entry<String, Object> entry : promotionMap.entrySet()) {
            String key = entry.getKey();
            if (!isSkuPricePromotionKey(key, cartType)) {
                continue;
            }
            PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
            searchParams.setSkuId(dataSku.getId());
            JSONObject promotionsObj = JSON.parseObject(JSON.toJSONString(entry.getValue()));
            searchParams.setPromotionId(promotionsObj.getString("id"));
            PromotionGoods promotionsGoods = this.getPromotionsGoods(searchParams);
            if (promotionsGoods == null || promotionsGoods.getPrice() == null) {
                continue;
            }
            BigDecimal promoPrice = promotionsGoods.getPrice();
            if (bestPrice == null || promoPrice.compareTo(bestPrice) < 0) {
                bestPrice = promoPrice;
            }
        }
        if (bestPrice != null) {
            dataSku.setPromotionFlag(true);
            dataSku.setPromotionPrice(bestPrice);
        } else {
            dataSku.setPromotionFlag(false);
            dataSku.setPromotionPrice(null);
        }
    }

    /**
     * 识别秒杀及拼团购物车中的价格促销缓存项。
     *
     * @param key 促销缓存键
     * @param cartType 购物车类型
     * @return 是否应按SKU促销价处理
     */
    private boolean isSkuPricePromotionKey(String key, String cartType) {
        if (key.contains(PromotionTypeEnum.SECKILL.name())) {
            return true;
        }
        return key.contains(PromotionTypeEnum.PINTUAN.name()) && CartTypeEnum.PINTUAN.name().equals(cartType);
    }

    /**
     * 将促销商品价格写入SKU展示字段，无有效促销价时清除展示标记。
     *
     * @param dataSku 待填充促销展示信息的SKU
     * @param promotionInfo 促销缓存项
     */
    private void setGoodsPromotionInfo(GoodsSku dataSku, Map.Entry<String, Object> promotionInfo) {
        JSONObject promotionsObj = JSON.parseObject(JSON.toJSONString(promotionInfo.getValue()));
        PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
        searchParams.setSkuId(dataSku.getId());
        searchParams.setPromotionId(promotionsObj.get("id").toString());
        PromotionGoods promotionsGoods = this.getPromotionsGoods(searchParams);
        if (promotionsGoods != null && promotionsGoods.getPrice() != null) {
            dataSku.setPromotionFlag(true);
            dataSku.setPromotionPrice(promotionsGoods.getPrice());
        } else {
            dataSku.setPromotionFlag(false);
            dataSku.setPromotionPrice(null);
        }
    }

}
