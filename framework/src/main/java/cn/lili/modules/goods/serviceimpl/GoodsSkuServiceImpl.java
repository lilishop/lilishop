package cn.lili.modules.goods.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.cache.Cache;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.message.MessageSendCallbackBuilder;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsGallery;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsOperationDTO;
import cn.lili.modules.goods.entity.dto.GoodsSearchParams;
import cn.lili.modules.goods.entity.dto.GoodsSkuDTO;
import cn.lili.modules.goods.entity.dto.GoodsSkuStockDTO;
import cn.lili.modules.goods.entity.enums.GoodsAuthEnum;
import cn.lili.modules.goods.entity.enums.GoodsStatusEnum;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.goods.entity.vos.GoodsSkuSpecVO;
import cn.lili.modules.goods.entity.vos.GoodsSkuVO;
import cn.lili.modules.goods.entity.vos.GoodsVO;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.goods.service.GoodsGalleryService;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.goods.sku.GoodsSkuBuilder;
import cn.lili.modules.goods.support.GoodsSkuReadSupport;
import cn.lili.modules.goods.support.GoodsSkuSpecAssembler;
import cn.lili.modules.goods.support.GoodsSkuStatusSupport;
import cn.lili.modules.goods.support.GoodsSkuStockExcelSupport;
import cn.lili.modules.goods.support.GoodsSkuStockManager;
import cn.lili.modules.goods.support.GoodsVOAssembler;
import cn.lili.modules.member.entity.dos.FootPrint;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.search.PromotionGoodsSearchParams;
import cn.lili.modules.promotion.entity.enums.CouponGetEnum;
import cn.lili.modules.promotion.service.CouponService;
import cn.lili.modules.promotion.service.MemberCouponService;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.promotion.support.SingleReductionSupport;
import cn.lili.modules.search.entity.dos.GoodsIndex;
import cn.lili.modules.search.service.GoodsIndexService;
import cn.lili.modules.stock.entity.dto.StockFlowContext;
import cn.lili.mybatis.util.PageUtil;
import cn.lili.rocketmq.tags.GoodsTagsEnum;
import com.alibaba.fastjson2.JSON;
import com.alibaba.fastjson2.JSONArray;
import com.alibaba.fastjson2.JSONObject;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import jakarta.servlet.http.HttpServletResponse;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.web.multipart.MultipartFile;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Collectors;

/**
 * 商品SKU业务层实现，复用基础读取和商品视图组件，不反向依赖完整商品业务服务。
 *
 * @author pikachu
 * @since 2020-02-23 15:18:56
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class GoodsSkuServiceImpl implements GoodsSkuService {

    /** 商品SKU数据访问 */
    private final GoodsSkuMapper goodsSkuMapper;

    /** 缓存服务 */
    private final Cache cache;

    /** 会员优惠券服务 */
    private final MemberCouponService memberCouponService;

    /** 商品相册服务 */
    private final GoodsGalleryService goodsGalleryService;

    /** 消息发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;

    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    /** 商品视图组装器 */
    private final GoodsVOAssembler goodsVOAssembler;

    /** SKU基础查询支持组件 */
    private final GoodsSkuReadSupport skuReads;

    /** SKU状态批量更新支持组件 */
    private final GoodsSkuStatusSupport skuStatus;

    /** 商品搜索索引服务 */
    private final GoodsIndexService goodsIndexService;

    /** 促销商品服务 */
    private final PromotionGoodsService promotionGoodsService;

    /** 优惠券服务 */
    private final CouponService couponService;

    /** SKU库存Excel导入导出支持组件 */
    private final GoodsSkuStockExcelSupport goodsSkuStockExcelSupport;

    /** SKU规格视图组装器 */
    private final GoodsSkuSpecAssembler goodsSkuSpecAssembler;

    /** SKU库存管理器 */
    private final GoodsSkuStockManager goodsSkuStockManager;

    @Override
    public GoodsSku getById(String id) {
        return goodsSkuMapper.selectById(id);
    }

    @Override
    public List<GoodsSku> listByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return Collections.emptyList();
        }
        return goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery().in(GoodsSku::getId, ids));
    }

    @Override
    public List<GoodsSku> listByIdsOrSns(Collection<String> codes) {
        if (codes == null || codes.isEmpty()) {
            return Collections.emptyList();
        }
        return goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery()
                .and(w -> w.in(GoodsSku::getId, codes).or().in(GoodsSku::getSn, codes)));
    }

    @Override
    public IPage<GoodsSku> page(IPage<GoodsSku> page, Wrapper<GoodsSku> queryWrapper) {
        return goodsSkuMapper.selectPage(page, queryWrapper);
    }

    @Override
    public List<GoodsSku> listByStoreId(String storeId) {
        return goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery().eq(GoodsSku::getStoreId, storeId));
    }

    @Override
    public long countAlertQuantity(String storeId) {
        return goodsSkuMapper.selectCount(Wrappers.<GoodsSku>lambdaQuery()
                .eq(CharSequenceUtil.isNotBlank(storeId), GoodsSku::getStoreId, storeId)
                .eq(GoodsSku::getMarketEnable, GoodsStatusEnum.UPPER.name())
                .apply("quantity < alert_quantity")
                .gt(GoodsSku::getAlertQuantity, 0));
    }

    @Override
    public boolean increaseQuantityDirectly(String skuId, int quantity) {
        return goodsSkuMapper.update(null, Wrappers.<GoodsSku>lambdaUpdate()
                .eq(GoodsSku::getId, skuId)
                .setSql("quantity = quantity + {0}", quantity)) > 0;
    }

    @Override
    public boolean reduceQuantityDirectly(String skuId, int quantity) {
        return goodsSkuMapper.update(null, Wrappers.<GoodsSku>lambdaUpdate()
                .eq(GoodsSku::getId, skuId)
                .ge(GoodsSku::getQuantity, quantity)
                .setSql("quantity = quantity - {0}", quantity)) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void add(Goods goods, GoodsOperationDTO goodsOperationDTO) {
        // 统一继承SPU的店铺、类型、推荐及审核信息，并由构建器生成规格JSON。
        List<GoodsSku> skuList = GoodsSkuBuilder.buildBatch(goods, goodsOperationDTO.getSkuList());
        // 新建商品始终生成新的SKU主键，复制商品携带的来源SKU ID不得用于新增或继承来源库存。
        skuList.forEach(sku -> sku.setId(null));
        this.renderGoodsSkuList(skuList, goodsOperationDTO);
        for (GoodsSku sku : skuList) {
            this.applyECouponQuantityOnSave(sku);
            this.extendOldSkuValue(sku);
            goodsSkuMapper.insert(sku);
        }
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void update(Goods goods, GoodsOperationDTO goodsOperationDTO) {
        // 编辑与新增使用同一构建规则，避免新增规格缺少公共字段或信任前端传入的归属信息。
        List<GoodsSku> skuList = GoodsSkuBuilder.buildBatch(goods, goodsOperationDTO.getSkuList());
        List<GoodsSku> list = goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery().eq(GoodsSku::getGoodsId, goods.getId()));
        List<GoodsSku> newSku = new ArrayList<>();
        List<GoodsSku> oldSku = new ArrayList<>();
        closePromotion(list, skuList);
        for (GoodsSku sku : skuList) {
            this.applyECouponQuantityOnSave(sku);
            this.extendOldSkuValue(sku);
            if (CharSequenceUtil.isEmpty(sku.getId())) {
                newSku.add(sku);
            } else {
                oldSku.add(sku);
            }
        }
        this.renderGoodsSkuList(newSku, goodsOperationDTO);
        this.renderGoodsSkuList(oldSku, goodsOperationDTO);
        for (GoodsSku sku : newSku) {
            goodsSkuMapper.insert(sku);
        }
        for (GoodsSku sku : oldSku) {
            goodsSkuMapper.updateById(sku);
        }
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void update(GoodsSku goodsSku) {
        goodsSkuMapper.updateById(goodsSku);
        cache.remove(GoodsSkuService.getCacheKeys(goodsSku.getId()));
        cache.put(GoodsSkuService.getCacheKeys(goodsSku.getId()), goodsSku);
    }

    @Override
    public void clearCache(String skuId) {
        cache.remove(GoodsSkuService.getCacheKeys(skuId));
        cache.remove(GoodsSkuService.getStockCacheKey(skuId));
    }

    @Override
    public GoodsSku getGoodsSkuByIdFromCache(String id) {
        return skuReads.getGoodsSkuByIdFromCache(id);
    }

    @Override
    public GoodsSku getCanPromotionGoodsSkuByIdFromCache(String skuId) {
        return this.getGoodsSkuByIdFromCache(skuId);
    }

    @Override
    public Map<String, Object> getGoodsSkuDetail(String goodsId, String skuId) {
        Map<String, Object> map = new HashMap<>(16);
        GoodsVO goodsVO = goodsVOAssembler.getGoodsVO(goodsId);
        if (goodsVO == null) {
            throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
        }
        if (CharSequenceUtil.isEmpty(skuId) || "undefined".equals(skuId)) {
            skuId = goodsVO.getSkuList().get(0).getId();
        }
        GoodsSku goodsSku = this.getGoodsSkuByIdFromCache(skuId);
        if (goodsSku == null) {
            throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
        }

        if (GoodsStatusEnum.DOWN.name().equals(goodsVO.getMarketEnable()) || !GoodsAuthEnum.PASS.name().equals(goodsVO.getAuthFlag()) || Boolean.TRUE.equals(goodsVO.getDeleteFlag())) {
            throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
        }

        GoodsIndex goodsIndex = goodsIndexService.findById(skuId);
        if (goodsIndex == null) {
            goodsIndex = goodsIndexService.buildGoodsIndex(goodsSku);
        }

        GoodsSkuVO goodsSkuDetail = this.getGoodsSkuVO(goodsSku);

        Map<String, Object> promotionMap = goodsIndex == null ? Collections.emptyMap() : goodsIndex.getPromotionMap();
        AuthUser currentUser = UserContext.getCurrentUser();
        if (promotionMap != null && !promotionMap.isEmpty()) {
            promotionMap = promotionMap.entrySet().stream().parallel().filter(i -> {
                JSONObject jsonObject = JSON.parseObject(String.valueOf(i.getValue()));
                if (i.getKey().contains(PromotionTypeEnum.COUPON.name()) && currentUser != null) {
                    Integer couponLimitNum = jsonObject.getInteger("couponLimitNum");
                    Coupon coupon = couponService.getById(jsonObject.getString("id"));
                    if (coupon == null || (coupon.getPublishNum() != 0 && coupon.getReceivedNum() >= coupon.getPublishNum())) {
                        return false;
                    }
                    if (couponLimitNum > 0) {
                        Long count = memberCouponService.getMemberCouponNum(currentUser.getId(), jsonObject.getString("id"));
                        if (count >= couponLimitNum) {
                            return false;
                        }
                    }
                }
                return (jsonObject.get("getType") == null || CouponGetEnum.FREE.name().equals(jsonObject.getString("getType")))
                        && (jsonObject.get("startTime") != null && jsonObject.getObject("startTime", Date.class).getTime() <= System.currentTimeMillis())
                        && (jsonObject.get("endTime") == null || jsonObject.getObject("endTime", Date.class).getTime() >= System.currentTimeMillis());
            }).collect(Collectors.toMap(Map.Entry::getKey, Map.Entry::getValue));

            Optional<Map.Entry<String, Object>> containsPromotion =
                    promotionMap.entrySet().stream().filter(i -> i.getKey().contains(PromotionTypeEnum.SECKILL.name()) || i.getKey().contains(PromotionTypeEnum.PINTUAN.name())).findFirst();
            if (containsPromotion.isPresent()) {
                JSONObject jsonObject = JSON.parseObject(String.valueOf(containsPromotion.get().getValue()));
                PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
                searchParams.setSkuId(skuId);
                searchParams.setPromotionId(jsonObject.getString("id"));
                PromotionGoods promotionsGoods = promotionGoodsService.getPromotionsGoods(searchParams);
                if (promotionsGoods != null && promotionsGoods.getPrice() != null) {
                    goodsSkuDetail.setPromotionFlag(true);
                    goodsSkuDetail.setPromotionPrice(promotionsGoods.getPrice());
                }
            } else {
                goodsSkuDetail.setPromotionFlag(false);
                goodsSkuDetail.setPromotionPrice(null);
            }
        }
        BigDecimal singlePrice = SingleReductionSupport.price(goodsSku, promotionMap);
        if (singlePrice == null && promotionMap != null) {
            promotionMap.keySet().removeIf(key -> key.startsWith(PromotionTypeEnum.SINGLE_REDUCTION.name() + "-"));
        }
        if (singlePrice != null && (goodsSkuDetail.getPromotionPrice() == null || singlePrice.compareTo(goodsSkuDetail.getPromotionPrice()) < 0)) {
            goodsSkuDetail.setPromotionFlag(true);
            goodsSkuDetail.setPromotionPrice(singlePrice);
        }
        if (goodsSkuDetail.getGoodsGalleryList() == null || goodsSkuDetail.getGoodsGalleryList().isEmpty()) {
            goodsSkuDetail.setGoodsGalleryList(goodsVO.getGoodsGalleryList());
        } else {
            goodsSkuDetail.getGoodsGalleryList().addAll(goodsVO.getGoodsGalleryList());
        }
        map.put("data", goodsSkuDetail);
        map.put("categoryName", resolveCategoryNames(goodsVO, goodsIndex));
        map.put("specs", this.groupBySkuAndSpec(goodsVO.getSkuList()));
        map.put("promotionMap", promotionMap);

        if (goodsVO.getGoodsParamsDTOList() != null && !goodsVO.getGoodsParamsDTOList().isEmpty()) {
            map.put("goodsParamsDTOList", goodsVO.getGoodsParamsDTOList());
        }

        if (currentUser != null) {
            FootPrint footPrint = new FootPrint(currentUser.getId(), goodsIndex.getStoreId(), goodsId, skuId);
            String destination = messageTopicProperties.getGoodsTopic() + ":" + GoodsTagsEnum.VIEW_GOODS.name();
            asyncSendIfPresent(destination, footPrint);
        }
        return map;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateGoodsSkuStatus(Goods goods) {
        LambdaUpdateWrapper<GoodsSku> updateWrapper = Wrappers.<GoodsSku>lambdaUpdate()
                .eq(GoodsSku::getGoodsId, goods.getId())
                .set(GoodsSku::getMarketEnable, goods.getMarketEnable())
                .set(GoodsSku::getAuthFlag, goods.getAuthFlag())
                .set(GoodsSku::getDeleteFlag, goods.getDeleteFlag());
        goodsSkuMapper.update(null, updateWrapper);
        this.clearCacheByGoodsId(goods.getId());
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateGoodsSkuStatusByStoreId(String storeId, String marketEnable, String authFlag) {
        skuStatus.updateByStoreId(storeId, marketEnable, authFlag);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateGoodsSkuStatusByGoodsIds(List<String> goodsIds, String marketEnable) {
        if (goodsIds == null || goodsIds.isEmpty()) {
            return;
        }
        goodsSkuMapper.update(null, Wrappers.<GoodsSku>lambdaUpdate()
                .in(GoodsSku::getGoodsId, goodsIds)
                .set(GoodsSku::getMarketEnable, marketEnable));
        List<GoodsSku> list = goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery().in(GoodsSku::getGoodsId, goodsIds));
        for (GoodsSku goodsSku : list) {
            this.clearCache(goodsSku.getId());
        }
    }

    @Override
    public List<GoodsSku> getGoodsSkuByIdFromCache(List<String> ids) {
        return skuReads.getGoodsSkuByIdFromCache(ids);
    }

    @Override
    public List<GoodsSkuVO> getGoodsListByGoodsId(String goodsId) {
        return skuReads.getGoodsListByGoodsId(goodsId);
    }

    @Override
    public List<GoodsSku> getGoodsSkuListByGoodsId(String goodsId) {
        return goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery().eq(GoodsSku::getGoodsId, goodsId));
    }

    @Override
    public List<GoodsSku> listByIdsAndStoreId(List<String> skuIds, String storeId) {
        return goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery()
                .in(GoodsSku::getId, skuIds)
                .eq(GoodsSku::getStoreId, storeId)
                .eq(GoodsSku::getDeleteFlag, false));
    }

    @Override
    public List<GoodsSku> listByGoodsIdAndStoreId(String goodsId, String storeId) {
        return goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery()
                .eq(GoodsSku::getGoodsId, goodsId)
                .eq(GoodsSku::getStoreId, storeId)
                .eq(GoodsSku::getDeleteFlag, false));
    }

    @Override
    public List<GoodsSkuVO> getGoodsSkuVOList(List<GoodsSku> list) {
        return goodsSkuSpecAssembler.toVOList(list);
    }

    @Override
    public GoodsSkuVO getGoodsSkuVO(GoodsSku goodsSku) {
        return goodsSkuSpecAssembler.toVO(goodsSku);
    }

    @Override
    public IPage<GoodsSku> getGoodsSkuByPage(GoodsSearchParams searchParams) {
        return goodsSkuMapper.selectPage(PageUtil.initPage(searchParams), searchParams.queryWrapper());
    }

    @Override
    public void queryExportStock(HttpServletResponse response, GoodsSearchParams searchParams) {
        goodsSkuStockExcelSupport.queryExportStock(response, searchParams);
    }

    @Override
    public void downloadStockTemplate(HttpServletResponse response) {
        goodsSkuStockExcelSupport.downloadStockTemplate(response);
    }

    @Override
    public void importStock(String storeId, MultipartFile file) {
        goodsSkuStockExcelSupport.importStock(storeId, file);
    }

    @Override
    public IPage<GoodsSkuDTO> getGoodsSkuDTOByPage(Page<GoodsSkuDTO> page, Wrapper<GoodsSkuDTO> queryWrapper) {
        return goodsSkuMapper.queryByParams(page, queryWrapper);
    }

    @Override
    public List<GoodsSku> getGoodsSkuByList(GoodsSearchParams searchParams) {
        return goodsSkuMapper.selectList(searchParams.queryWrapper());
    }

    @Override
    public void updateStocks(List<GoodsSkuStockDTO> goodsSkuStockDTOS) {
        goodsSkuStockManager.updateStocks(goodsSkuStockDTOS);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateStocks(List<GoodsSkuStockDTO> goodsSkuStockDTOS, StockFlowContext flowContext) {
        goodsSkuStockManager.updateStocks(goodsSkuStockDTOS, flowContext);
    }

    @Override
    public void updateStocksByType(List<GoodsSkuStockDTO> goodsSkuStockDTOS) {
        goodsSkuStockManager.updateStocksByType(goodsSkuStockDTOS);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateStocksByType(List<GoodsSkuStockDTO> goodsSkuStockDTOS, StockFlowContext flowContext) {
        goodsSkuStockManager.updateStocksByType(goodsSkuStockDTOS, flowContext);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateAlertQuantity(GoodsSkuStockDTO goodsSkuStockDTO) {
        goodsSkuStockManager.updateAlertQuantity(goodsSkuStockDTO);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void batchUpdateAlertQuantity(List<GoodsSkuStockDTO> goodsSkuStockDTOS) {
        goodsSkuStockManager.batchUpdateAlertQuantity(goodsSkuStockDTOS);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateStock(String skuId, Integer quantity) {
        goodsSkuStockManager.updateStock(skuId, quantity);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateStock(String skuId, Integer quantity, StockFlowContext flowContext) {
        goodsSkuStockManager.updateStock(skuId, quantity, flowContext);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateStockFromCardKeySync(String skuId, Integer quantity) {
        goodsSkuStockManager.updateStockFromCardKeySync(skuId, quantity);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateStock(String skuId, Integer quantity, String type) {
        goodsSkuStockManager.updateStock(skuId, quantity, type);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateStock(String skuId, Integer quantity, String type, StockFlowContext flowContext) {
        goodsSkuStockManager.updateStock(skuId, quantity, type, flowContext);
    }

    @Override
    public Integer getStock(String skuId) {
        return goodsSkuStockManager.getStock(skuId);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateGoodsStock(List<GoodsSku> goodsSkus) {
        goodsSkuStockManager.updateGoodsStock(goodsSkus);
    }

    @Override
    public List<String> getSkuIdsByGoodsId(String goodsId) {
        return goodsSkuMapper.getGoodsSkuIdByGoodsId(goodsId);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean deleteAndInsertGoodsSkus(List<GoodsSku> goodsSkus) {
        if (goodsSkus == null || goodsSkus.isEmpty()) {
            return false;
        }
        for (GoodsSku sku : goodsSkus) {
            if (CharSequenceUtil.isBlank(sku.getId()) || goodsSkuMapper.selectById(sku.getId()) == null) {
                goodsSkuMapper.insert(sku);
            } else {
                goodsSkuMapper.updateById(sku);
            }
        }
        return true;
    }

    @Override
    public Long countSkuNum(String storeId) {
        return goodsSkuMapper.selectCount(Wrappers.<GoodsSku>lambdaQuery().eq(GoodsSku::getStoreId, storeId));
    }

    @Override
    public void renderGoodsSkuList(List<GoodsSku> goodsSkuList, GoodsOperationDTO goodsOperationDTO) {
        for (GoodsSku goodsSku : goodsSkuList) {
            extendOldSkuValue(goodsSku);
            this.renderImages(goodsSku, goodsOperationDTO.getGoodsGalleryList());
            applyECouponQuantityOnSave(goodsSku);
        }
    }

    @Override
    public void updateGoodsSkuBuyCount(String skuId, int buyCount) {
        goodsSkuMapper.update(null, Wrappers.<GoodsSku>lambdaUpdate()
                .eq(GoodsSku::getId, skuId)
                .set(GoodsSku::getBuyCount, buyCount));
    }

    @Override
    public void updateGoodsSkuVirtualSales(String skuId, int virtualSales) {
        goodsSkuMapper.update(null, Wrappers.<GoodsSku>lambdaUpdate()
                .eq(GoodsSku::getId, skuId)
                .set(GoodsSku::getVirtualSales, virtualSales));
        cache.remove(GoodsSkuService.getCacheKeys(skuId));
    }

    @Override
    public void batchUpdateGoodsSkuVirtualSales(List<String> skuIds, int virtualSales) {
        if (skuIds == null || skuIds.isEmpty()) {
            return;
        }
        goodsSkuMapper.update(null, Wrappers.<GoodsSku>lambdaUpdate()
                .in(GoodsSku::getId, skuIds)
                .set(GoodsSku::getVirtualSales, virtualSales));
        skuIds.forEach(id -> cache.remove(GoodsSkuService.getCacheKeys(id)));
    }

    @Override
    public void updateGoodsSkuGrade(String goodsId, double grade, int commentNum) {
        goodsSkuMapper.update(null, Wrappers.<GoodsSku>lambdaUpdate()
                .eq(GoodsSku::getGoodsId, goodsId)
                .set(GoodsSku::getGrade, grade)
                .set(GoodsSku::getCommentNum, commentNum));
    }

    @Override
    public Integer getGoodsStock(String goodsId) {
        return goodsSkuStockManager.getGoodsStock(goodsId);
    }

    @Override
    public Boolean freight(List<String> goodsId, String templateId) {
        return goodsSkuMapper.update(null, Wrappers.<GoodsSku>lambdaUpdate()
                .in(GoodsSku::getGoodsId, goodsId)
                .set(GoodsSku::getFreightTemplateId, templateId)) > 0;
    }

    /**
     * 优先使用SKU规格图片，单规格未生成规格JSON或未配置规格图片时回退到商品主图。
     *
     * @param goodsSku    待填充图片的SKU
     * @param goodsImages 商品主图列表，无图片时保持原值
     */
    void renderImages(GoodsSku goodsSku, List<String> goodsImages) {
        if (goodsImages == null || goodsImages.isEmpty()) {
            return;
        }
        JSONObject jsonObject = JSON.parseObject(goodsSku.getSpecs());
        JSONArray imageArray = jsonObject == null ? null : jsonObject.getJSONArray("images");
        List<String> images = imageArray == null ? null : imageArray.toJavaList(String.class);
        GoodsGallery goodsGallery;
        if (images != null && !images.isEmpty()) {
            goodsGallery = goodsGalleryService.getGoodsGallery(images.get(0));
        } else {
            goodsGallery = goodsGalleryService.getGoodsGallery(goodsImages.get(0));
        }

        goodsSku.setBig(goodsGallery.getOriginal());
        goodsSku.setOriginal(goodsGallery.getOriginal());
        goodsSku.setThumbnail(goodsGallery.getThumbnail());
        goodsSku.setSmall(goodsGallery.getSmall());
    }

    /**
     * 关闭已从商品规格列表中删除的SKU所关联的促销。
     *
     * @param list    保存前的SKU列表
     * @param skuList 本次保留的SKU列表
     */
    private void closePromotion(List<GoodsSku> list, List<GoodsSku> skuList) {
        List<String> skuIds = skuList.stream().map(GoodsSku::getId).filter(CharSequenceUtil::isNotEmpty).collect(Collectors.toList());
        List<GoodsSku> deleteSkuList = list.stream().filter(i -> !skuIds.contains(i.getId())).collect(Collectors.toList());
        for (GoodsSku deleteSku : deleteSkuList) {
            promotionGoodsService.deletePromotionGoods(Collections.singletonList(deleteSku.getId()));
        }
    }

    /**
     * 优先读取商品分类名称，缺失时使用索引中的分类名称路径。
     *
     * @param goodsVO    商品详情
     * @param goodsIndex 商品索引信息
     * @return 分类名称数组，均未配置时为null
     */
    private String[] resolveCategoryNames(GoodsVO goodsVO, GoodsIndex goodsIndex) {
        List<String> names = goodsVO != null ? goodsVO.getCategoryName() : null;
        if (names != null && !names.isEmpty()) {
            return names.toArray(new String[0]);
        }
        if (goodsIndex != null && CharSequenceUtil.isNotEmpty(goodsIndex.getCategoryNamePath())) {
            return goodsIndex.getCategoryNamePath().split(",");
        }
        return null;
    }

    /**
     * 查询商品下全部SKU并逐项清理缓存。
     *
     * @param goodsId 商品ID
     */
    private void clearCacheByGoodsId(String goodsId) {
        List<GoodsSku> goodsSkuList = goodsSkuMapper.selectList(Wrappers.<GoodsSku>lambdaQuery().eq(GoodsSku::getGoodsId, goodsId));
        for (GoodsSku goodsSku : goodsSkuList) {
            this.clearCache(goodsSku.getId());
        }
    }

    /**
     * 电子券SKU保存时保留已有库存，新SKU初始化为零，避免编辑覆盖券码库存。
     *
     * @param goodsSku 待处理SKU
     */
    private void applyECouponQuantityOnSave(GoodsSku goodsSku) {
        if (GoodsTypeEnum.E_COUPON.name().equals(goodsSku.getGoodsType())) {
            GoodsSku existing = CharSequenceUtil.isNotEmpty(goodsSku.getId()) ? this.getById(goodsSku.getId()) : null;
            goodsSku.setQuantity(existing != null && existing.getQuantity() != null ? existing.getQuantity() : 0);
        }
    }

    /**
     * 更新SKU时保留已有评论、浏览、销量及评分统计。
     *
     * @param goodsSku 待处理SKU
     */
    private void extendOldSkuValue(GoodsSku goodsSku) {
        if (CharSequenceUtil.isNotEmpty(goodsSku.getGoodsId()) && CharSequenceUtil.isNotEmpty(goodsSku.getId())) {
            GoodsSku oldSku = this.getGoodsSkuByIdFromCache(goodsSku.getId());
            if (oldSku != null) {
                goodsSku.setCommentNum(oldSku.getCommentNum());
                goodsSku.setViewCount(oldSku.getViewCount());
                goodsSku.setBuyCount(oldSku.getBuyCount());
                goodsSku.setVirtualSales(oldSku.getVirtualSales());
                goodsSku.setGrade(oldSku.getGrade());
            }
        }
    }

    /**
     * 委托规格组件按SKU和规格组装展示数据。
     *
     * @param goodsSkuVOList SKU展示数据列表
     * @return SKU规格展示列表
     */
    private List<GoodsSkuSpecVO> groupBySkuAndSpec(List<GoodsSkuVO> goodsSkuVOList) {
        return goodsSkuSpecAssembler.groupBySkuAndSpec(goodsSkuVOList);
    }

    /**
     * 消息模板已配置时异步发送消息，沿用公共发送回调。
     *
     * @param destination 消息目标主题及标签
     * @param payload     待发送消息内容
     */
    private void asyncSendIfPresent(String destination, Object payload) {
        if (liliMessageTemplate != null) {
            liliMessageTemplate.asyncSend(destination, payload, MessageSendCallbackBuilder.commonCallback());
        }
    }

}
