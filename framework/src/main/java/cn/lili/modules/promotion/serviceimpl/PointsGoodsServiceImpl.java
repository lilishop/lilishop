package cn.lili.modules.promotion.serviceimpl;

import cn.hutool.core.map.MapUtil;
import cn.hutool.core.text.CharSequenceUtil;
import com.alibaba.fastjson2.JSON;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.promotion.entity.dos.PointsGoods;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.search.BasePromotionsSearchParams;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.entity.vos.PointsGoodsVO;
import cn.lili.modules.promotion.mapper.PointsGoodsMapper;
import cn.lili.modules.promotion.service.PointsGoodsService;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.promotion.support.PromotionLifecycleSupport;
import cn.lili.modules.promotion.tools.PromotionTools;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.beans.BeanUtils;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.*;

/**
 * 积分商品业务层实现
 *
 * @author paulG
 * @since 2020/8/21
 **/
@Service
@Slf4j
@RequiredArgsConstructor
public class PointsGoodsServiceImpl implements PointsGoodsService {

    /** 积分商品持久层 */
    private final PointsGoodsMapper pointsGoodsMapper;

    /** 促销生命周期支撑组件 */
    private final PromotionLifecycleSupport promotionLifecycle;

    /** 促销商品服务 */
    private final PromotionGoodsService promotionGoodsService;

    /** 规格商品服务 */
    private final GoodsSkuService goodsSkuService;

    @Override
    public PointsGoods getById(String id) {
        return promotionLifecycle.getById(pointsGoodsMapper, id);
    }

    @Override
    public List<PointsGoods> list(Wrapper<PointsGoods> queryWrapper) {
        return promotionLifecycle.list(pointsGoodsMapper, queryWrapper);
    }

    @Override
    public long count(Wrapper<PointsGoods> queryWrapper) {
        return promotionLifecycle.count(pointsGoodsMapper, queryWrapper);
    }

    @Override
    public boolean updateById(PointsGoods entity) {
        return promotionLifecycle.updateById(pointsGoodsMapper, entity);
    }

    @Override
    public <S extends BasePromotionsSearchParams> IPage<PointsGoods> pageFindAll(S searchParams, PageVO page) {
        return promotionLifecycle.pageFindAll(pointsGoodsMapper, searchParams, page);
    }

    @Override
    public <S extends BasePromotionsSearchParams> List<PointsGoods> listFindAll(S searchParams) {
        return promotionLifecycle.listFindAll(pointsGoodsMapper, searchParams);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean savePromotions(PointsGoods promotions) {
        return promotionLifecycle.savePromotions(pointsGoodsMapper, this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateStatus(List<String> ids, Long startTime, Long endTime) {
        return promotionLifecycle.updateStatus(pointsGoodsMapper, this, ids, startTime, endTime);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean savePointsGoodsBatch(List<PointsGoods> promotionsList) {
        List<PromotionGoods> promotionGoodsList = new ArrayList<>();
        for (PointsGoods pointsGoods : promotionsList) {
            this.initPromotion(pointsGoods);
            this.checkPromotions(pointsGoods);
            if (this.checkSkuDuplicate(pointsGoods.getSkuId(), null) == null) {
                pointsGoods.setPromotionName("积分商品活动");
            } else {
                throw new ServiceException(ResultCode.PROMOTION_LOG_EXIST, "商品id为" + pointsGoods.getSkuId() +
                        "的商品已参加积分商品活动！");
            }
            GoodsSku goodsSku = this.checkSkuExist(pointsGoods.getSkuId());
            pointsGoods.setStoreId(goodsSku.getStoreId());
            pointsGoods.setStoreName(goodsSku.getStoreName());

        }
        boolean saveBatch = !promotionsList.isEmpty();
        for (PointsGoods pointsGoods : promotionsList) {
            pointsGoodsMapper.insert(pointsGoods);
        }
        if (saveBatch) {
            for (PointsGoods pointsGoods : promotionsList) {
                GoodsSku goodsSku = this.checkSkuExist(pointsGoods.getSkuId());
                PromotionGoods promotionGoods = new PromotionGoods(pointsGoods, goodsSku);
                promotionGoods.setPromotionType(PromotionTypeEnum.POINTS_GOODS.name());
                promotionGoods.setScopeId(pointsGoods.getSkuId());
                promotionGoodsList.add(promotionGoods);
            }
            boolean saveOrUpdateBatch = this.promotionGoodsService.saveOrUpdateBatch(promotionGoodsList);
            if (saveOrUpdateBatch) {
                for (PointsGoods pointsGoods : promotionsList) {
                    this.updateGoodsIndex(pointsGoods);
                }
            }

        }
        return saveBatch;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updatePromotions(PointsGoods promotions) {
        boolean result = false;
        this.checkStatus(promotions);
        this.checkPromotions(promotions);
        if (this.checkSkuDuplicate(promotions.getSkuId(), promotions.getId()) == null) {
            result = this.updateById(promotions);
            if (this.updatePromotionsGoods(promotions)) {
                this.updateGoodsIndex(promotions);
            }
        }
        return result;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removePromotions(List<String> ids) {
        for (String id : ids) {
            PointsGoods pointsGoods = this.getById(id);
            if (pointsGoods == null) {
                log.error(ResultCode.POINT_GOODS_NOT_EXIST.message());
                ids.remove(id);
            }
        }
        this.promotionGoodsService.deletePromotionGoods(ids);
        return ids != null && !ids.isEmpty() && pointsGoodsMapper.deleteBatchIds(ids) > 0;
    }

    @Override
    public PointsGoodsVO getPointsGoodsDetail(String id) {
        PointsGoods pointsGoods = this.checkExist(id);
        PointsGoodsVO pointsGoodsVO = new PointsGoodsVO();
        BeanUtils.copyProperties(pointsGoods, pointsGoodsVO);
        pointsGoodsVO.setGoodsSku(this.checkSkuExist(pointsGoods.getSkuId()));
        return pointsGoodsVO;
    }

    @Override
    public PointsGoodsVO getPointsGoodsDetailBySkuId(String skuId) {
        QueryWrapper<PointsGoods> queryWrapper = new QueryWrapper<PointsGoods>().eq("sku_id", skuId);
        queryWrapper.and(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.START));
        List<PointsGoods> matched = pointsGoodsMapper.selectList(queryWrapper);
        PointsGoods pointsGoods = matched == null || matched.isEmpty() ? null : matched.get(0);
        if (pointsGoods == null) {
            log.error("skuId为" + skuId + "的积分商品不存在！");
            throw new ServiceException();
        }
        PointsGoodsVO pointsGoodsVO = new PointsGoodsVO();
        BeanUtils.copyProperties(pointsGoods, pointsGoodsVO);
        pointsGoodsVO.setGoodsSku(this.checkSkuExist(pointsGoods.getSkuId()));
        return pointsGoodsVO;
    }

    @Override
    public void checkPromotions(PointsGoods promotions) {
        promotionLifecycle.checkPromotions(this, promotions);
        GoodsSku goodsSku = this.checkSkuExist(promotions.getSkuId());
        if (promotions.getActiveStock() > goodsSku.getQuantity()) {
            throw new ServiceException(ResultCode.POINT_GOODS_ACTIVE_STOCK_ERROR);
        }
    }

    @Override
    public void checkStatus(PointsGoods promotions) {
        promotionLifecycle.checkStatus(this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updatePromotionsGoods(PointsGoods promotions) {
        this.promotionGoodsService.deletePromotionGoods(Collections.singletonList(promotions.getId()));
        return this.promotionGoodsService.save(new PromotionGoods(promotions, this.checkSkuExist(promotions.getSkuId())));
    }

    @Override
    public PromotionTypeEnum getPromotionType() {
        return PromotionTypeEnum.POINTS_GOODS;
    }

    @Override
    public boolean allowExistSame() {
        return true;
    }

    /**
     * 检查积分商品存在
     *
     * @param id 积分商品id
     * @return 积分商品信息
     */
    private PointsGoods checkExist(String id) {
        PointsGoods pointsGoods = this.getById(id);
        if (pointsGoods == null) {
            log.error("id为{}的积分商品不存在！", id);
            throw new ServiceException();
        }
        return pointsGoods;
    }

    /**
     * 检查积分商品是否重复存在
     *
     * @param skuId 商品SkuId
     * @param id    积分商品ID（可选）
     * @return 积分商品信息
     */
    private PointsGoods checkSkuDuplicate(String skuId, String id) {
        QueryWrapper<PointsGoods> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("sku_id", skuId);
        if (CharSequenceUtil.isNotEmpty(id)) {
            queryWrapper.ne("id", id);
        }
        queryWrapper.and(i -> i
                .or(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.START))
                .or(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.NEW)));
        List<PointsGoods> matched = pointsGoodsMapper.selectList(queryWrapper);
        return matched == null || matched.isEmpty() ? null : matched.get(0);
    }

    /**
     * 检查商品Sku是否存
     *
     * @param skuId skuId
     * @return 商品sku
     */
    private GoodsSku checkSkuExist(String skuId) {
        GoodsSku goodsSku = this.goodsSkuService.getCanPromotionGoodsSkuByIdFromCache(skuId);
        if (goodsSku == null) {
            log.error("商品ID为" + skuId + "的商品不存在！");
            throw new ServiceException();
        }
        return goodsSku;
    }

}
