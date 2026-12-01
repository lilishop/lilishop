package cn.lili.modules.goods.serviceimpl;

import cn.hutool.core.collection.CollUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.modules.appointment.support.AppointmentGoodsMetadataSupport;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsGallery;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsOperationDTO;
import cn.lili.modules.goods.entity.dto.GoodsParamsItemDTO;
import cn.lili.modules.goods.entity.dto.GoodsSearchParams;
import cn.lili.modules.goods.entity.enums.GoodsAuthEnum;
import cn.lili.modules.goods.entity.enums.GoodsStatusEnum;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.goods.entity.vos.GoodsNumVO;
import cn.lili.modules.goods.entity.vos.GoodsVO;
import cn.lili.modules.goods.mapper.GoodsMapper;
import cn.lili.modules.goods.service.GoodsGalleryService;
import cn.lili.modules.goods.service.GoodsSearchParamService;
import cn.lili.modules.goods.service.GoodsService;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.goods.support.CardKeyPoolSupport;
import cn.lili.modules.goods.support.GoodsMarketAuditManager;
import cn.lili.modules.goods.support.GoodsStockAggregateSupport;
import cn.lili.modules.goods.support.GoodsStoreMarketSupport;
import cn.lili.modules.goods.support.GoodsStoreMetadataSupport;
import cn.lili.modules.goods.support.GoodsVOAssembler;
import cn.lili.modules.goods.util.GoodsCodeGenerator;
import cn.lili.modules.member.entity.dto.EvaluationQueryParams;
import cn.lili.modules.member.mapper.MemberEvaluationMapper;
import cn.lili.modules.store.entity.dos.FreightTemplate;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.entity.vos.StoreVO;
import cn.lili.modules.store.service.FreightTemplateService;
import cn.lili.modules.store.service.StoreService;
import cn.lili.modules.system.aspect.annotation.SystemLogPoint;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.GoodsSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.mybatis.util.PageUtil;
import com.alibaba.fastjson2.JSON;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * 商品业务层实现，商品查询、库存汇总、卡密池及预约发品通过独立组件协作，避免服务相互依赖。
 *
 * @author pikachu
 * @since 2020-02-23 15:18:56
 */
@Service
@RequiredArgsConstructor
public class GoodsServiceImpl implements GoodsService {

    /** 商品数据访问 */
    private final GoodsMapper goodsMapper;

    /** 系统设置服务 */
    private final SettingService settingService;

    /** 商品相册服务 */
    private final GoodsGalleryService goodsGalleryService;

    /** 商品SKU服务 */
    private final GoodsSkuService goodsSkuService;

    /** 店铺服务 */
    private final StoreService storeService;

    /** 会员评价数据访问 */
    private final MemberEvaluationMapper memberEvaluationMapper;

    /** 卡密池支持组件 */
    private final CardKeyPoolSupport cardKeyPoolSupport;

    /** 预约发品元数据支持组件 */
    private final AppointmentGoodsMetadataSupport appointmentGoodsMetadataSupport;

    /** 运费模板服务 */
    private final FreightTemplateService freightTemplateService;

    /** 商品视图缓存 */
    private final Cache<GoodsVO> cache;

    /** 商品参数倒排服务 */
    private final GoodsSearchParamService goodsSearchParamService;

    /** 商品视图组装器 */
    private final GoodsVOAssembler goodsVOAssembler;

    /** 商品库存汇总支持组件 */
    private final GoodsStockAggregateSupport stockAggregates;

    /** 店铺元数据同步支持组件 */
    private final GoodsStoreMetadataSupport storeMetadata;

    /** 按店铺上下架支持组件 */
    private final GoodsStoreMarketSupport storeMarkets;

    /** 商品审核与上下架管理器 */
    private final GoodsMarketAuditManager goodsMarketAuditManager;

    @Override
    public Goods getById(String id) {
        return goodsMapper.selectById(id);
    }

    @Override
    public List<Goods> listByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return Collections.emptyList();
        }
        return goodsMapper.selectList(Wrappers.<Goods>lambdaQuery().in(Goods::getId, ids));
    }

    @Override
    public Goods getByIdAndStoreId(String id, String storeId) {
        return goodsMapper.selectOne(Wrappers.<Goods>lambdaQuery()
                .eq(Goods::getId, id)
                .eq(Goods::getStoreId, storeId));
    }

    @Override
    public List<Goods> getByBrandIds(List<String> brandIds) {
        return goodsMapper.selectList(Wrappers.<Goods>lambdaQuery().in(Goods::getBrandId, brandIds));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void underStoreGoods(String storeId) {
        storeMarkets.underStoreGoods(storeId);
    }

    @Override
    public long getGoodsCountByCategory(String categoryId) {
        return goodsMapper.selectCount(Wrappers.<Goods>lambdaQuery()
                .like(Goods::getCategoryPath, categoryId)
                .eq(Goods::getDeleteFlag, false));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    @SystemLogPoint(description = "添加商品", customerLog = "'新增商品名称:['+#goodsOperationDTO.goodsName+']'")
    public String addGoods(GoodsOperationDTO goodsOperationDTO) {
        filterGoodsSensitiveWords(goodsOperationDTO);
        Goods goods = new Goods(goodsOperationDTO);
        if (CharSequenceUtil.isBlank(goods.getSpuSn())) {
            goods.setSpuSn(GoodsCodeGenerator.spuCode());
        }
        this.checkGoods(goods);
        if (goodsOperationDTO.getGoodsGalleryList() != null && !goodsOperationDTO.getGoodsGalleryList().isEmpty()) {
            this.setGoodsGalleryParam(goodsOperationDTO.getGoodsGalleryList().get(0), goods);
        }

        int totalStock = 0;
        if (goodsOperationDTO.getSkuList() != null && !goodsOperationDTO.getSkuList().isEmpty()) {
            for (Map<String, Object> sku : goodsOperationDTO.getSkuList()) {
                Object quantityObj = sku.get("quantity");
                if (quantityObj != null) {
                    totalStock += Integer.parseInt(quantityObj.toString());
                }
            }
        }

        if (totalStock == 0) {
            goods.setMarketEnable(GoodsStatusEnum.DOWN.name());
        }

        goodsMapper.insert(goods);
        if (goods.getParams() != null) {
            goodsSearchParamService.syncByGoodsId(goods.getId(), goods.getParams());
        }
        this.goodsSkuService.add(goods, goodsOperationDTO);
        if (goodsOperationDTO.getGoodsGalleryList() != null && !goodsOperationDTO.getGoodsGalleryList().isEmpty()) {
            this.goodsGalleryService.add(goodsOperationDTO.getGoodsGalleryList(), goods.getId());
        }
        if (GoodsTypeEnum.APPOINTMENT_GOODS.name().equals(goods.getGoodsType())) {
            appointmentGoodsMetadataSupport.syncGoodsExtFromPublish(goods.getId(), goodsOperationDTO);
        }
        return goods.getId();
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    @SystemLogPoint(description = "修改商品", customerLog = "'操作的商品ID:['+#goodsId+']'")
    public void editGoods(GoodsOperationDTO goodsOperationDTO, String goodsId) {
        filterGoodsSensitiveWords(goodsOperationDTO);
        Goods goods = new Goods(goodsOperationDTO);
        goods.setId(goodsId);
        this.checkGoods(goods);
        if (goodsOperationDTO.getGoodsGalleryList() != null && !goodsOperationDTO.getGoodsGalleryList().isEmpty()) {
            this.setGoodsGalleryParam(goodsOperationDTO.getGoodsGalleryList().get(0), goods);
        }

        int totalStock = 0;
        if (goodsOperationDTO.getSkuList() != null && !goodsOperationDTO.getSkuList().isEmpty()) {
            for (Map<String, Object> sku : goodsOperationDTO.getSkuList()) {
                Object quantityObj = sku.get("quantity");
                if (quantityObj != null) {
                    totalStock += Integer.parseInt(quantityObj.toString());
                }
            }
        }

        if (totalStock == 0) {
            goods.setMarketEnable(GoodsStatusEnum.DOWN.name());
        }

        // 修改商品
        goodsMapper.updateById(goods);
        LambdaUpdateWrapper<Goods> scheduleClearWrapper = Wrappers.<Goods>lambdaUpdate()
                .eq(Goods::getId, goodsId)
                .set(Goods::getScheduledUpperTime, null)
                .set(Goods::getScheduledUpperReason, null)
                .set(Goods::getScheduledDownTime, null)
                .set(Goods::getScheduledDownReason, null);
        goodsMapper.update(null, scheduleClearWrapper);
        if (goods.getParams() != null) {
            goodsSearchParamService.syncByGoodsId(goods.getId(), goods.getParams());
        }
        this.goodsSkuService.update(goods, goodsOperationDTO);
        if (goodsOperationDTO.getGoodsGalleryList() != null && !goodsOperationDTO.getGoodsGalleryList().isEmpty()) {
            this.goodsGalleryService.add(goodsOperationDTO.getGoodsGalleryList(), goods.getId());
        }
        if (GoodsAuthEnum.TOBEAUDITED.name().equals(goods.getAuthFlag())) {
            this.notifyGoodsDelete(Collections.singletonList(goodsId));
        }
        if (GoodsTypeEnum.APPOINTMENT_GOODS.name().equals(goods.getGoodsType())) {
            appointmentGoodsMetadataSupport.syncGoodsExtFromPublish(goodsId, goodsOperationDTO);
        }
        cache.remove(CachePrefix.GOODS.getPrefix() + goodsId);
    }

    @Override
    public GoodsVO getGoodsVO(String goodsId) {
        return goodsVOAssembler.getGoodsVO(goodsId);
    }

    @Override
    public IPage<Goods> queryByParams(GoodsSearchParams goodsSearchParams) {
        return goodsMapper.selectPage(PageUtil.initPage(goodsSearchParams), goodsSearchParams.queryWrapper());
    }

    @Override
    public GoodsNumVO getGoodsNumVO(GoodsSearchParams goodsSearchParams) {
        GoodsNumVO goodsNumVO = new GoodsNumVO();
        QueryWrapper<Goods> baseWrapper = goodsSearchParams.queryWrapper();
        List<Map<String, Object>> results = goodsMapper.selectMaps(
                baseWrapper.select(
                        "COUNT(CASE WHEN auth_flag = 'PASS' AND market_enable = 'UPPER' THEN 1 END) as upperGoodsNum",
                        "COUNT(CASE WHEN auth_flag = 'PASS' AND market_enable = 'DOWN' THEN 1 END) as downGoodsNum",
                        "COUNT(CASE WHEN auth_flag = 'TOBEAUDITED' THEN 1 END) as auditGoodsNum",
                        "COUNT(CASE WHEN auth_flag = 'REFUSE' THEN 1 END) as refuseGoodsNum"
                )
        );
        if (!results.isEmpty()) {
            Map<String, Object> result = results.get(0);
            goodsNumVO.setUpperGoodsNum(((Number) result.get("upperGoodsNum")).intValue());
            goodsNumVO.setDownGoodsNum(((Number) result.get("downGoodsNum")).intValue());
            goodsNumVO.setAuditGoodsNum(((Number) result.get("auditGoodsNum")).intValue());
            goodsNumVO.setRefuseGoodsNum(((Number) result.get("refuseGoodsNum")).intValue());
        } else {
            goodsNumVO.setUpperGoodsNum(0);
            goodsNumVO.setDownGoodsNum(0);
            goodsNumVO.setAuditGoodsNum(0);
            goodsNumVO.setRefuseGoodsNum(0);
        }
        return goodsNumVO;
    }

    @Override
    public List<Goods> queryListByParams(GoodsSearchParams goodsSearchParams) {
        return goodsMapper.selectList(goodsSearchParams.queryWrapper());
    }

    @Override
    @SystemLogPoint(description = "审核商品", customerLog = "'操作的商品ID:['+#goodsIds+']，操作后商品状态:['+#goodsAuthEnum+']'")
    @Transactional(rollbackFor = Exception.class)
    public boolean auditGoods(List<String> goodsIds, GoodsAuthEnum goodsAuthEnum) {
        return goodsMarketAuditManager.auditGoods(goodsIds, goodsAuthEnum);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    @SystemLogPoint(description = "商品状态操作", customerLog = "'操作类型:['+#goodsStatusEnum+']，操作对象:['+#goodsIds+']，操作原因:['+#underReason+']'")
    public Boolean updateGoodsMarketAble(List<String> goodsIds, GoodsStatusEnum goodsStatusEnum, String underReason) {
        return goodsMarketAuditManager.updateGoodsMarketAble(goodsIds, goodsStatusEnum, underReason);
    }

    @Override
    @SystemLogPoint(description = "店铺关闭下架商品", customerLog = "'操作类型:['+#goodsStatusEnum+']，操作对象:['+#storeId+']，操作原因:['+#underReason+']'")
    public Boolean updateGoodsMarketAbleByStoreId(String storeId, GoodsStatusEnum goodsStatusEnum, String underReason) {
        return goodsMarketAuditManager.updateGoodsMarketAbleByStoreId(storeId, goodsStatusEnum, underReason);
    }

    @Override
    @SystemLogPoint(description = "管理员关闭下架商品", customerLog = "'操作类型:['+#goodsStatusEnum+']，操作对象:['+#goodsIds+']，操作原因:['+#underReason+']'")
    @Transactional(rollbackFor = Exception.class)
    public Boolean managerUpdateGoodsMarketAble(List<String> goodsIds, GoodsStatusEnum goodsStatusEnum, String underReason) {
        return goodsMarketAuditManager.managerUpdateGoodsMarketAble(goodsIds, goodsStatusEnum, underReason);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    @SystemLogPoint(description = "删除商品", customerLog = "'操作对象:['+#goodsIds+']'")
    public Boolean deleteGoods(List<String> goodsIds) {
        LambdaUpdateWrapper<Goods> updateWrapper = this.getUpdateWrapperByStoreAuthority();
        updateWrapper.set(Goods::getMarketEnable, GoodsStatusEnum.DOWN.name());
        updateWrapper.set(Goods::getDeleteFlag, true);
        updateWrapper.in(Goods::getId, goodsIds);
        goodsMapper.update(null, updateWrapper);

        LambdaQueryWrapper<Goods> queryWrapper = this.getQueryWrapperByStoreAuthority();
        queryWrapper.in(Goods::getId, goodsIds);
        List<Goods> goodsList = goodsMapper.selectList(queryWrapper);
        List<String> goodsCacheKeys = new ArrayList<>();
        for (Goods goods : goodsList) {
            this.goodsSkuService.updateGoodsSkuStatus(goods);
            goodsCacheKeys.add(CachePrefix.GOODS.getPrefix() + goods.getId());
            if (GoodsTypeEnum.E_COUPON.name().equals(goods.getGoodsType())) {
                List<GoodsSku> skus = goodsSkuService.getGoodsSkuListByGoodsId(goods.getId());
                for (GoodsSku sku : skus) {
                    cardKeyPoolSupport.softDeletePoolOnSkuRemove(sku.getId());
                }
            }
        }
        cache.multiDel(goodsCacheKeys);
        this.notifyGoodsDelete(goodsIds);
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean freight(List<String> goodsIds, String templateId) {
        if (goodsIds == null || goodsIds.isEmpty()) {
            return true;
        }

        AuthUser authUser = UserContext.requireStoreUser();

        FreightTemplate freightTemplate = freightTemplateService.getById(templateId);
        if (freightTemplate == null) {
            throw new ServiceException(ResultCode.FREIGHT_TEMPLATE_NOT_EXIST);
        }
        if (authUser != null && !freightTemplate.getStoreId().equals(authUser.getStoreId())) {
            throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
        }

        List<String> distinctGoodsIds = goodsIds.stream().distinct().collect(Collectors.toList());
        if (authUser != null) {
            long count = goodsMapper.selectCount(Wrappers.<Goods>lambdaQuery()
                    .in(Goods::getId, distinctGoodsIds)
                    .eq(Goods::getStoreId, authUser.getStoreId()));
            if (count != distinctGoodsIds.size()) {
                throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
            }
        }

        LambdaUpdateWrapper<Goods> lambdaUpdateWrapper = Wrappers.lambdaUpdate();
        lambdaUpdateWrapper.set(Goods::getTemplateId, templateId);
        lambdaUpdateWrapper.in(Goods::getId, distinctGoodsIds);
        if (authUser != null) {
            lambdaUpdateWrapper.eq(Goods::getStoreId, authUser.getStoreId());
        }
        List<String> goodsCache = distinctGoodsIds.stream().map(item -> CachePrefix.GOODS.getPrefix() + item).collect(Collectors.toList());
        cache.multiDel(goodsCache);
        goodsSkuService.freight(distinctGoodsIds, templateId);
        return goodsMapper.update(null, lambdaUpdateWrapper) > 0;
    }

    @Override
    public void updateStock(String goodsId) {
        stockAggregates.updateStock(goodsId);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateGoodsCommentNum(String goodsId, String skuId) {
        GoodsSku goodsSku = goodsSkuService.getGoodsSkuByIdFromCache(skuId);
        if (goodsSku == null) {
            return;
        }

        Goods goods = this.getById(goodsId);
        EvaluationQueryParams queryParams = new EvaluationQueryParams();
        queryParams.setGoodsId(goodsId);
        long count = memberEvaluationMapper.selectCount(queryParams.queryWrapper());
        goods.setCommentNum((int) count);

        queryParams.setGrade("GOOD");
        long goodCount = memberEvaluationMapper.selectCount(queryParams.queryWrapper());
        if (count != 0) {
            double rate = (double) goodCount / count;
            rate = Math.round(rate * 100.0) / 100.0;
            goods.setGrade(rate * 100);
        } else {
            goods.setGrade(100.0);
        }

        goodsMapper.updateById(goods);
        goodsSkuService.updateGoodsSkuGrade(goodsId, goods.getGrade(), goods.getCommentNum());
        cache.remove(CachePrefix.GOODS.getPrefix() + goodsId);
    }

    @Override
    public void updateGoodsBuyCount(String goodsId, int buyCount) {
        goodsMapper.update(null, Wrappers.<Goods>lambdaUpdate()
                .eq(Goods::getId, goodsId)
                .set(Goods::getBuyCount, buyCount));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void updateStoreDetail(Store store) {
        storeMetadata.updateStoreDetail(store);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void scheduleGoodsMarket(List<String> goodsIds, GoodsStatusEnum status, Date triggerTime, String reason) {
        goodsMarketAuditManager.scheduleGoodsMarket(goodsIds, status, triggerTime, reason);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void cancelGoodsMarketSchedule(String goodsId, GoodsStatusEnum status) {
        goodsMarketAuditManager.cancelGoodsMarketSchedule(goodsId, status);
    }

    @Override
    public long countStoreGoodsNum(String storeId) {
        return goodsMapper.selectCount(Wrappers.<Goods>lambdaQuery().eq(Goods::getStoreId, storeId));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void categoryGoodsName(String categoryId) {
        List<Goods> list = goodsMapper.selectList(Wrappers.<Goods>lambdaQuery().like(Goods::getCategoryPath, categoryId));
        list.parallelStream().forEach(goods -> cache.remove(CachePrefix.GOODS.getPrefix() + goods.getId()));
    }

    @Override
    public void addGoodsCommentNum(Integer commentNum, String goodsId) {
        goodsMapper.update(null, Wrappers.<Goods>lambdaUpdate()
                .set(Goods::getCommentNum, commentNum)
                .eq(Goods::getId, goodsId));
    }

    /**
     * 广播商品删除消息，供索引与下游缓存清理
     *
     * @param goodsIds 商品ID列表
     */
    @Transactional
    public void notifyGoodsDelete(List<String> goodsIds) {
        goodsMarketAuditManager.notifyGoodsDelete(goodsIds);
    }

    /**
     * 过滤商品名称、卖点、详情及参数项中的敏感词
     *
     * @param goodsOperationDTO 商品操作参数
     */
    private void filterGoodsSensitiveWords(GoodsOperationDTO goodsOperationDTO) {
        if (goodsOperationDTO == null) {
            return;
        }
        goodsOperationDTO.setGoodsName(SensitiveWordsHelper.filter(SensitiveFilterScene.GOODS, goodsOperationDTO.getGoodsName()));
        goodsOperationDTO.setSellingPoint(SensitiveWordsHelper.filter(SensitiveFilterScene.GOODS, goodsOperationDTO.getSellingPoint()));
        goodsOperationDTO.setIntro(SensitiveWordsHelper.filter(SensitiveFilterScene.GOODS, goodsOperationDTO.getIntro()));
        goodsOperationDTO.setMobileIntro(SensitiveWordsHelper.filter(SensitiveFilterScene.GOODS, goodsOperationDTO.getMobileIntro()));
        if (CollUtil.isNotEmpty(goodsOperationDTO.getGoodsParamsDTOList())) {
            for (GoodsParamsItemDTO goodsParamsItemDTO : goodsOperationDTO.getGoodsParamsDTOList()) {
                goodsParamsItemDTO.setParamName(SensitiveWordsHelper.filter(SensitiveFilterScene.GOODS, goodsParamsItemDTO.getParamName()));
                goodsParamsItemDTO.setParamValue(SensitiveWordsHelper.filter(SensitiveFilterScene.GOODS, goodsParamsItemDTO.getParamValue()));
            }
        }
    }

    /**
     * 根据首张商品原图填充商品实体各尺寸展示图字段
     *
     * @param origin 原图地址
     * @param goods  商品实体
     */
    private void setGoodsGalleryParam(String origin, Goods goods) {
        GoodsGallery goodsGallery = goodsGalleryService.getGoodsGallery(origin);
        goods.setOriginal(goodsGallery.getOriginal());
        goods.setSmall(goodsGallery.getSmall());
        goods.setThumbnail(goodsGallery.getThumbnail());
    }

    /**
     * 校验商品类型、运费模板、归属店铺权限并初始化默认统计值与审核状态
     *
     * @param goods 待保存或更新的商品实体
     */
    private void checkGoods(Goods goods) {
        switch (goods.getGoodsType()) {
            case "PHYSICAL_GOODS":
                if ("0".equals(goods.getTemplateId())) {
                    throw new ServiceException(ResultCode.PHYSICAL_GOODS_NEED_TEMP);
                }
                break;
            case "VIRTUAL_GOODS":
            case "E_COUPON":
            case "APPOINTMENT_GOODS":
                if (!"0".equals(goods.getTemplateId())) {
                    goods.setTemplateId("0");
                }
                break;
            default:
                throw new ServiceException(ResultCode.GOODS_TYPE_ERROR);
        }

        Goods oldGoods = null;
        if (goods.getId() != null) {
            oldGoods = this.checkExist(goods.getId());
        } else {
            goods.setCommentNum(0);
            goods.setBuyCount(0);
            goods.setQuantity(0);
            goods.setGrade(100.0);
        }

        Setting setting = settingService.get(SettingEnum.GOODS_SETTING.name());
        GoodsSetting goodsSetting = JSON.parseObject(setting.getSettingValue(), GoodsSetting.class);
        AuthUser currentUser = Objects.requireNonNull(UserContext.getCurrentUser());
        if (currentUser.getRole().equals(UserEnums.STORE)) {
            if (oldGoods != null && !currentUser.getStoreId().equals(oldGoods.getStoreId())) {
                throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
            }
            StoreVO storeDetail = this.storeService.getStoreDetail();
            goods.setStoreId(storeDetail.getId());
            goods.setStoreName(storeDetail.getStoreName());
            goods.setSelfOperated(storeDetail.getSelfOperated());
            Boolean needsReview = goodsSetting.getGoodsCheck();
            if (Boolean.TRUE.equals(storeDetail.getSelfOperated())
                    && goodsSetting.getSelfOperatedGoodsCheck() != null) {
                needsReview = goodsSetting.getSelfOperatedGoodsCheck();
            }
            goods.setAuthFlag(Boolean.TRUE.equals(needsReview)
                    ? GoodsAuthEnum.TOBEAUDITED.name() : GoodsAuthEnum.PASS.name());
        } else {
            throw new ServiceException(ResultCode.STORE_NOT_LOGIN_ERROR);
        }
    }

    /**
     * 校验商品是否存在，不存在时抛出业务异常
     *
     * @param goodsId 商品ID
     * @return 商品实体
     */
    private Goods checkExist(String goodsId) {
        Goods goods = getById(goodsId);
        if (goods == null) {
            throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
        }
        return goods;
    }

    /**
     * 构造带当前登录店铺权限限定条件的更新包装器
     *
     * @return 绑定 storeId 的更新包装器
     */
    private LambdaUpdateWrapper<Goods> getUpdateWrapperByStoreAuthority() {
        AuthUser authUser = UserContext.requireStoreUser();
        return Wrappers.<Goods>lambdaUpdate().eq(Goods::getStoreId, authUser.getStoreId());
    }

    /**
     * 构造带当前登录店铺权限限定条件的查询包装器
     *
     * @return 绑定 storeId 的查询包装器
     */
    private LambdaQueryWrapper<Goods> getQueryWrapperByStoreAuthority() {
        AuthUser authUser = UserContext.requireStoreUser();
        return Wrappers.<Goods>lambdaQuery().eq(Goods::getStoreId, authUser.getStoreId());
    }

}
