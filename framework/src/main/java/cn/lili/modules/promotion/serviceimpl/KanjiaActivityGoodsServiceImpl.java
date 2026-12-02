package cn.lili.modules.promotion.serviceimpl;

import java.math.BigDecimal;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.enums.GoodsStatusEnum;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.promotion.entity.dos.KanjiaActivityGoods;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.KanjiaActivityGoodsDTO;
import cn.lili.modules.promotion.entity.dto.KanjiaActivityGoodsOperationDTO;
import cn.lili.modules.promotion.entity.dto.search.BasePromotionsSearchParams;
import cn.lili.modules.promotion.entity.dto.search.KanjiaActivityGoodsParams;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.entity.vos.kanjia.KanjiaActivityGoodsListVO;
import cn.lili.modules.promotion.entity.vos.kanjia.KanjiaActivityGoodsVO;
import cn.lili.modules.promotion.mapper.KanJiaActivityGoodsMapper;
import cn.lili.modules.promotion.service.KanjiaActivityGoodsService;
import cn.lili.modules.promotion.service.PromotionConflictService;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.promotion.support.PromotionLifecycleSupport;
import cn.lili.modules.promotion.tools.PromotionTools;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.beans.BeanUtils;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.List;

/**
 * 砍价业务层实现
 *
 * @author qiuqiu
 * @since 2021/7/1
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class KanjiaActivityGoodsServiceImpl implements KanjiaActivityGoodsService {

    /** 砍价活动商品持久层 */
    private final KanJiaActivityGoodsMapper kanJiaActivityGoodsMapper;

    /** 促销生命周期支撑组件 */
    private final PromotionLifecycleSupport promotionLifecycle;

    /** 促销商品服务 */
    private final PromotionGoodsService promotionGoodsService;

    /** 商品规格服务 */
    private final GoodsSkuService goodsSkuService;

    /** 促销冲突校验服务 */
    private final PromotionConflictService promotionConflictService;

    @Override
    public KanjiaActivityGoods getById(String id) {
        return promotionLifecycle.getById(kanJiaActivityGoodsMapper, id);
    }

    @Override
    public List<KanjiaActivityGoods> list(Wrapper<KanjiaActivityGoods> queryWrapper) {
        return promotionLifecycle.list(kanJiaActivityGoodsMapper, queryWrapper);
    }

    @Override
    public long count(Wrapper<KanjiaActivityGoods> queryWrapper) {
        return promotionLifecycle.count(kanJiaActivityGoodsMapper, queryWrapper);
    }

    @Override
    public boolean updateById(KanjiaActivityGoods entity) {
        return promotionLifecycle.updateById(kanJiaActivityGoodsMapper, entity);
    }

    @Override
    public <S extends BasePromotionsSearchParams> IPage<KanjiaActivityGoods> pageFindAll(S searchParams, PageVO page) {
        return promotionLifecycle.pageFindAll(kanJiaActivityGoodsMapper, searchParams, page);
    }

    @Override
    public <S extends BasePromotionsSearchParams> List<KanjiaActivityGoods> listFindAll(S searchParams) {
        return promotionLifecycle.listFindAll(kanJiaActivityGoodsMapper, searchParams);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean savePromotions(KanjiaActivityGoods promotions) {
        return promotionLifecycle.savePromotions(kanJiaActivityGoodsMapper, this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updatePromotions(KanjiaActivityGoods promotions) {
        return promotionLifecycle.updatePromotions(kanJiaActivityGoodsMapper, this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateStatus(List<String> ids, Long startTime, Long endTime) {
        return promotionLifecycle.updateStatus(kanJiaActivityGoodsMapper, this, ids, startTime, endTime);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean removePromotions(List<String> ids) {
        return promotionLifecycle.removePromotions(kanJiaActivityGoodsMapper, this, ids);
    }

    @Override
    public void checkPromotions(KanjiaActivityGoods promotions) {
        promotionLifecycle.checkPromotions(this, promotions);
    }

    @Override
    public void checkStatus(KanjiaActivityGoods promotions) {
        promotionLifecycle.checkStatus(this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updatePromotionsGoods(KanjiaActivityGoods promotions) {
        return promotionLifecycle.updatePromotionsGoods(this, promotions);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean add(KanjiaActivityGoodsOperationDTO kanJiaActivityGoodsOperationDTO) {
        List<KanjiaActivityGoods> kanjiaActivityGoodsList = new ArrayList<>();
        List<PromotionGoods> promotionGoodsList = new ArrayList<>();
        for (KanjiaActivityGoodsDTO kanJiaActivityGoodsDTO : kanJiaActivityGoodsOperationDTO.getPromotionGoodsList()) {
            // 根据skuId查询商品信息
            GoodsSku goodsSku = this.checkSkuExist(kanJiaActivityGoodsDTO.getSkuId());
            // 参数检测
            this.checkParam(kanJiaActivityGoodsDTO, goodsSku);
            // 检测同一时间段是否存在相同的商品
            PromotionTools.checkPromotionTime(kanJiaActivityGoodsOperationDTO.getStartTime(), kanJiaActivityGoodsOperationDTO.getEndTime());
            kanJiaActivityGoodsDTO.setStartTime(kanJiaActivityGoodsOperationDTO.getStartTime());
            kanJiaActivityGoodsDTO.setEndTime(kanJiaActivityGoodsOperationDTO.getEndTime());
            // 检测同一时间段不能允许添加相同的商品
            if (this.checkSkuDuplicate(kanJiaActivityGoodsDTO) != null) {
                throw new ServiceException("商品id为" + goodsSku.getId() + "的商品已参加砍价商品活动！");
            }
            promotionConflictService.checkSkuExclusiveConflict(PromotionTypeEnum.KANJIA, goodsSku.getId(),
                    kanJiaActivityGoodsDTO.getStartTime(), kanJiaActivityGoodsDTO.getEndTime(),
                    kanJiaActivityGoodsDTO.getId(), goodsSku.getGoodsName());
            kanJiaActivityGoodsDTO.setGoodsSku(goodsSku);
            kanJiaActivityGoodsDTO.setGoodsId(goodsSku.getGoodsId());
            kanJiaActivityGoodsDTO.setSkuId(kanJiaActivityGoodsDTO.getSkuId());
            kanJiaActivityGoodsDTO.setThumbnail(goodsSku.getThumbnail());
            kanJiaActivityGoodsDTO.setGoodsName(goodsSku.getGoodsName());
            kanJiaActivityGoodsDTO.setOriginalPrice(goodsSku.getPrice());
            kanJiaActivityGoodsDTO.setScopeId(goodsSku.getId());
            kanjiaActivityGoodsList.add(kanJiaActivityGoodsDTO);
        }
        boolean result = !kanjiaActivityGoodsList.isEmpty();
        for (KanjiaActivityGoods kanjiaActivityGoods : kanjiaActivityGoodsList) {
            kanJiaActivityGoodsMapper.insert(kanjiaActivityGoods);
        }
        if (result) {
            for (KanjiaActivityGoods kanjiaActivityGoods : kanjiaActivityGoodsList) {
                PromotionGoods promotionGoods = new PromotionGoods();
                BeanUtils.copyProperties(kanjiaActivityGoods, promotionGoods);
                promotionGoods.setQuantity(kanjiaActivityGoods.getStock());
                promotionGoods.setPromotionId(kanjiaActivityGoods.getId());
                promotionGoods.setPromotionType(PromotionTypeEnum.KANJIA.name());
                promotionGoods.setTitle(PromotionTypeEnum.KANJIA.name() + "-" + kanjiaActivityGoods.getGoodsName());
                promotionGoods.setScopeType(PromotionsScopeTypeEnum.PORTION_GOODS.name());
                promotionGoods.setScopeId(kanjiaActivityGoods.getSkuId());
                promotionGoods.setPromotionType(PromotionTypeEnum.KANJIA.name());
                promotionGoodsList.add(promotionGoods);
            }
            boolean saveBatch = this.promotionGoodsService.saveBatch(promotionGoodsList);
            if (saveBatch) {
                for (KanjiaActivityGoods kanjiaActivityGoods : kanjiaActivityGoodsList) {
                    this.updateGoodsIndex(kanjiaActivityGoods);
                }
            }
        }

        return result;
    }

    @Override
    public IPage<KanjiaActivityGoodsListVO> kanjiaGoodsVOPage(KanjiaActivityGoodsParams kanjiaActivityGoodsParams, PageVO pageVO) {
        return kanJiaActivityGoodsMapper.kanjiaActivityGoodsVOPage(PageUtil.initPage(pageVO), kanjiaActivityGoodsParams.queryWrapper());
    }

    @Override
    public KanjiaActivityGoodsDTO getKanjiaGoodsDetail(String goodsId) {
        KanjiaActivityGoods kanjiaActivityGoods = this.getById(goodsId);
        if (kanjiaActivityGoods == null) {
            log.error("id为" + goodsId + "的砍价商品不存在！");
            throw new ServiceException();
        }
        KanjiaActivityGoodsDTO kanjiaActivityGoodsDTO = new KanjiaActivityGoodsDTO();
        BeanUtils.copyProperties(kanjiaActivityGoods, kanjiaActivityGoodsDTO);
        GoodsSku goodsSku = this.goodsSkuService.getCanPromotionGoodsSkuByIdFromCache(kanjiaActivityGoods.getSkuId());
        if (goodsSku != null) {
            kanjiaActivityGoodsDTO.setGoodsSku(goodsSku);
        }
        return kanjiaActivityGoodsDTO;
    }

    @Override
    public KanjiaActivityGoods getKanjiaGoodsBySkuId(String skuId) {
        KanjiaActivityGoods kanjiaActivityGoods = kanJiaActivityGoodsMapper.selectOne(
                new LambdaQueryWrapper<KanjiaActivityGoods>()
                        .eq(KanjiaActivityGoods::getSkuId, skuId)
                        .ge(KanjiaActivityGoods::getEndTime, new Date())
                        .le(KanjiaActivityGoods::getStartTime, new Date()));
        if (kanjiaActivityGoods != null && PromotionsStatusEnum.START.name().equals(kanjiaActivityGoods.getPromotionStatus())) {
            return kanjiaActivityGoods;
        }
        return null;
    }

    @Override
    public KanjiaActivityGoodsVO getKanJiaGoodsVO(String id) {

        KanjiaActivityGoodsVO kanJiaActivityGoodsVO = new KanjiaActivityGoodsVO();
        //获取砍价商品
        KanjiaActivityGoods kanJiaActivityGoods = this.getById(id);
        if (kanJiaActivityGoods == null) {
            throw new ServiceException(ResultCode.KANJIA_ACTIVITY_NOT_FOUND_ERROR);
        }
        //获取商品SKU
        GoodsSku goodsSku = this.goodsSkuService.getCanPromotionGoodsSkuByIdFromCache(kanJiaActivityGoods.getSkuId());

        if (goodsSku == null) {
            throw new ServiceException(ResultCode.KANJIA_ACTIVITY_NOT_FOUND_ERROR);
        }
        //填写活动商品价格、剩余数量
        kanJiaActivityGoodsVO.setGoodsSku(goodsSku);
        kanJiaActivityGoodsVO.setStock(kanJiaActivityGoods.getStock());
        kanJiaActivityGoodsVO.setPurchasePrice(kanJiaActivityGoods.getPurchasePrice());
        //返回商品数据
        return kanJiaActivityGoodsVO;

    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean updateKanjiaActivityGoods(KanjiaActivityGoodsDTO kanJiaActivityGoodsDTO) {
        //校验砍价商品是否存在
        KanjiaActivityGoods dbKanJiaActivityGoods = this.getKanjiaGoodsDetail(kanJiaActivityGoodsDTO.getId());
        //校验当前活动是否已经开始,只有新建的未开始的活动可以编辑
        if (!dbKanJiaActivityGoods.getPromotionStatus().equals(PromotionsStatusEnum.NEW.name())) {
            throw new ServiceException(ResultCode.PROMOTION_UPDATE_ERROR);
        }
        //获取当前sku信息
        GoodsSku goodsSku = this.checkSkuExist(kanJiaActivityGoodsDTO.getSkuId());
        //校验商品状态
        if (goodsSku.getMarketEnable().equals(GoodsStatusEnum.DOWN.name())) {
            throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
        }
        //常规校验砍价商品参数
        this.checkParam(kanJiaActivityGoodsDTO, goodsSku);
        //检测开始结束时间是否正确
        PromotionTools.checkPromotionTime(kanJiaActivityGoodsDTO.getStartTime(), kanJiaActivityGoodsDTO.getEndTime());
        //检测同一时间段不能允许添加相同的商品
        if (this.checkSkuDuplicate(kanJiaActivityGoodsDTO) != null) {
            throw new ServiceException("商品id为" + goodsSku.getId() + "的商品已参加砍价商品活动！");
        }
        promotionConflictService.checkSkuExclusiveConflict(PromotionTypeEnum.KANJIA, goodsSku.getId(),
                kanJiaActivityGoodsDTO.getStartTime(), kanJiaActivityGoodsDTO.getEndTime(),
                kanJiaActivityGoodsDTO.getId(), goodsSku.getGoodsName());
        this.promotionGoodsService.deletePromotionGoods(Collections.singletonList(kanJiaActivityGoodsDTO.getId()));
        PromotionGoods promotionGoods = new PromotionGoods(kanJiaActivityGoodsDTO);
        this.promotionGoodsService.save(promotionGoods);
        this.updateGoodsIndex(kanJiaActivityGoodsDTO);
        //修改数据库
        return this.updateById(kanJiaActivityGoodsDTO);
    }

    @Override
    public void deleteByGoodsIds(List<String> goodsIds) {
        kanJiaActivityGoodsMapper.delete(new LambdaQueryWrapper<KanjiaActivityGoods>().in(KanjiaActivityGoods::getGoodsId, goodsIds));
    }

    @Override
    public PromotionTypeEnum getPromotionType() {
        return PromotionTypeEnum.KANJIA;
    }

    /**
     * 检查商品Sku是否存在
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

    /**
     * 检查参与砍价商品参数
     *
     * @param kanJiaActivityGoodsDTO 砍价商品信息
     * @param goodsSku               商品sku信息
     */
    private void checkParam(KanjiaActivityGoodsDTO kanJiaActivityGoodsDTO, GoodsSku goodsSku) {
        //校验商品是否存在
        if (goodsSku == null) {
            throw new ServiceException(ResultCode.PROMOTION_GOODS_NOT_EXIT);
        }
        //校验商品状态
        if (goodsSku.getMarketEnable().equals(GoodsStatusEnum.DOWN.name())) {
            throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
        }
        //校验活动库存是否超出此sku的库存
        if (goodsSku.getQuantity() < kanJiaActivityGoodsDTO.getStock()) {
            throw new ServiceException(ResultCode.KANJIA_GOODS_ACTIVE_STOCK_ERROR);
        }
        //校验最低购买金额不能高于商品金额
        if (kanJiaActivityGoodsDTO.getPurchasePrice() == null || goodsSku.getPrice().compareTo(kanJiaActivityGoodsDTO.getPurchasePrice()) < 0) {
            throw new ServiceException(ResultCode.KANJIA_GOODS_ACTIVE_PRICE_ERROR);
        }
        //校验结算价格不能超过商品金额
        if (kanJiaActivityGoodsDTO.getSettlementPrice() == null || goodsSku.getPrice().compareTo(kanJiaActivityGoodsDTO.getSettlementPrice()) < 0) {
            throw new ServiceException(ResultCode.KANJIA_GOODS_ACTIVE_SETTLEMENT_PRICE_ERROR);
        }
        //校验最高砍价金额
        if (kanJiaActivityGoodsDTO.getHighestPrice() == null || kanJiaActivityGoodsDTO.getHighestPrice().compareTo(goodsSku.getPrice()) > 0 || kanJiaActivityGoodsDTO.getHighestPrice().compareTo(BigDecimal.ZERO) <= 0) {
            throw new ServiceException(ResultCode.KANJIA_GOODS_ACTIVE_HIGHEST_PRICE_ERROR);
        }
        //校验最低砍价金额
        if (kanJiaActivityGoodsDTO.getLowestPrice() == null || kanJiaActivityGoodsDTO.getLowestPrice().compareTo(goodsSku.getPrice()) > 0 || kanJiaActivityGoodsDTO.getLowestPrice().compareTo(BigDecimal.ZERO) <= 0) {
            throw new ServiceException(ResultCode.KANJIA_GOODS_ACTIVE_LOWEST_PRICE_ERROR);
        }
        //校验最低砍价金额不能高于最高砍价金额
        if (kanJiaActivityGoodsDTO.getLowestPrice().compareTo(kanJiaActivityGoodsDTO.getHighestPrice()) > 0) {
            throw new ServiceException(ResultCode.KANJIA_GOODS_ACTIVE_LOWEST_PRICE_ERROR);
        }
    }

    /**
     * 检查砍价商品是否重复存在
     *
     * @param kanJiaActivityGoodsDTO 砍价商品
     * @return 砍价商品信息
     */
    private KanjiaActivityGoods checkSkuDuplicate(KanjiaActivityGoodsDTO kanJiaActivityGoodsDTO) {
        QueryWrapper<KanjiaActivityGoods> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("sku_id", kanJiaActivityGoodsDTO.getSkuId());
        if (kanJiaActivityGoodsDTO != null && CharSequenceUtil.isNotEmpty(kanJiaActivityGoodsDTO.getId())) {
            queryWrapper.ne("id", kanJiaActivityGoodsDTO.getId());
        }
        queryWrapper.and(i -> i
                .or(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.START))
                .or(PromotionTools.queryPromotionStatus(PromotionsStatusEnum.NEW)));
        return kanJiaActivityGoodsMapper.selectOne(queryWrapper);
    }
}