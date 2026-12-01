package cn.lili.modules.goods.serviceimpl;

import cn.hutool.core.collection.CollUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.SnowFlake;
import cn.lili.modules.goods.entity.dos.CardKey;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.CardKeyAddDTO;
import cn.lili.modules.goods.entity.dto.CardKeyImportDTO;
import cn.lili.modules.goods.entity.dto.search.CardKeySearchParams;
import cn.lili.modules.goods.entity.enums.CardKeyStatusEnum;
import cn.lili.modules.goods.entity.enums.GoodsAuthEnum;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.goods.entity.vo.CardKeyImportResultVO;
import cn.lili.modules.goods.entity.vo.CardKeyPoolVO;
import cn.lili.modules.goods.entity.vo.CardKeyStatsVO;
import cn.lili.modules.goods.entity.vo.CardKeyVO;
import cn.lili.modules.goods.mapper.CardKeyMapper;
import cn.lili.modules.goods.service.CardKeyService;
import cn.lili.modules.goods.service.GoodsService;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.goods.support.CardKeyAllocationSupport;
import cn.lili.modules.goods.support.CardKeyImportSupport;
import cn.lili.modules.goods.support.CardKeyPoolSupport;
import cn.lili.modules.goods.support.CardKeyTradeSupport;
import cn.lili.modules.goods.util.CardKeySecretUtil;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.order.entity.dos.Order;
import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.order.order.mapper.OrderMapper;
import cn.lili.modules.order.order.service.OrderItemService;
import cn.lili.modules.order.order.serviceimpl.ECouponFulfillmentService;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.entity.enums.StoreStatusEnum;
import cn.lili.modules.store.service.StoreService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import jakarta.servlet.http.HttpServletResponse;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.web.multipart.MultipartFile;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * 电子卡券卡密服务实现。
 * <p>
 * 卡密库内明文存储。{@link #fulfillAfterPayment} 保留支付履约兼容入口，
 * 普通购买、拼团与满赠均委托独立履约编排，不反向调用完整订单服务；勿与 VIRTUAL 核销链（TAKE）混用。
 *
 * @author Mike
 * @date 2026-07-31
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class CardKeyServiceImpl implements CardKeyService {

    /** 卡密数据访问 */
    private final CardKeyMapper cardKeyMapper;

    /** 卡密分配支持组件 */
    private final CardKeyAllocationSupport cardKeyAllocationSupport;

    /** 电子卡券履约编排服务 */
    private final ECouponFulfillmentService eCouponFulfillmentService;

    /** 卡密池库存同步支持组件 */
    private final CardKeyPoolSupport cardKeyPoolSupport;

    /** 商品SKU服务 */
    private final GoodsSkuService goodsSkuService;

    /** 商品服务 */
    private final GoodsService goodsService;

    /** 店铺服务 */
    private final StoreService storeService;

    /** 卡密加解密工具 */
    private final CardKeySecretUtil cardKeySecretUtil;

    /** 订单数据访问 */
    private final OrderMapper orderMapper;

    /** 订单项服务 */
    private final OrderItemService orderItemService;

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void fulfillAfterPayment(String orderSn) {
        eCouponFulfillmentService.fulfillAfterPayment(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public CardKeyImportResultVO importExcel(String skuId, MultipartFile file) {
        GoodsSku sku = validateSkuForManage(skuId, UserContext.requireNonBlankStoreId());
        List<CardKeyImportDTO> rows = CardKeyImportSupport.parseImportFile(file);
        if (rows.size() > CardKeyImportSupport.IMPORT_MAX_ROWS) {
            throw new ServiceException(ResultCode.CARD_KEY_IMPORT_LIMIT);
        }
        return importBatch(sku.getId(), rows);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public CardKeyPoolVO addCardKey(CardKeyAddDTO dto) {
        GoodsSku sku = validateSkuForManage(dto.getSkuId(), UserContext.requireNonBlankStoreId());
        CardKeyImportResultVO result = importBatch(sku.getId(), CollUtil.newArrayList(
                new CardKeyImportDTO(null, dto.getCardNo(), dto.getCardSecret())));
        if (result.getSuccessCount() == 0) {
            CardKeyImportResultVO.FailRow failRow = result.getFailRows().get(0);
            throw new ServiceException(ResultCode.ERROR, failRow.getReason());
        }
        CardKey cardKey = cardKeyMapper.selectOne(Wrappers.<CardKey>lambdaQuery()
                .eq(CardKey::getSkuId, sku.getId())
                .eq(CardKey::getCardNo, dto.getCardNo().trim())
                .eq(CardKey::getDeleteFlag, false)
                .last("LIMIT 1"));
        return toPoolVO(cardKey);
    }

    @Override
    public IPage<CardKeyPoolVO> page(CardKeySearchParams params) {
        params.setStoreId(UserContext.requireNonBlankStoreId());
        if (CharSequenceUtil.isNotBlank(params.getSkuId())) {
            validateSkuForManage(params.getSkuId(), params.getStoreId());
        }
        CardKeyImportSupport.validateTimeRange(params.getCreateTimeStart(), params.getCreateTimeEnd());
        LambdaQueryWrapper<CardKey> wrapper = CardKeyImportSupport.buildListWrapper(params);
        Page<CardKey> page = cardKeyMapper.selectPage(Page.of(params.getPageNumber(), params.getPageSize()), wrapper);
        Page<CardKeyPoolVO> voPage = new Page<>(page.getCurrent(), page.getSize(), page.getTotal());
        voPage.setRecords(page.getRecords().stream().map(this::toPoolVO).collect(Collectors.toList()));
        return voPage;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void voidCard(String id) {
        CardKey cardKey = cardKeyMapper.selectById(id);
        if (cardKey == null || Boolean.TRUE.equals(cardKey.getDeleteFlag())) {
            throw new ServiceException(ResultCode.CARD_KEY_NOT_FOUND);
        }
        if (!UserContext.requireNonBlankStoreId().equals(cardKey.getStoreId())) {
            throw new ServiceException(ResultCode.CARD_KEY_STORE_ACCESS_DENIED);
        }
        validateSkuForManage(cardKey.getSkuId(), cardKey.getStoreId());
        if (!CardKeyStatusEnum.UNUSED.name().equals(cardKey.getStatus())) {
            throw new ServiceException(ResultCode.CARD_KEY_CANNOT_VOID);
        }
        cardKeyMapper.update(null, Wrappers.<CardKey>lambdaUpdate()
                .eq(CardKey::getId, id)
                .set(CardKey::getStatus, CardKeyStatusEnum.VOIDED.name()));
        syncSkuStock(cardKey.getSkuId());
    }

    @Override
    public CardKeyStatsVO stats(String skuId) {
        validateSkuForManage(skuId, UserContext.requireNonBlankStoreId());
        CardKeyStatsVO vo = new CardKeyStatsVO();
        vo.setSkuId(skuId);
        vo.setUnusedCount(countByStatus(skuId, CardKeyStatusEnum.UNUSED));
        vo.setReservedCount(countByStatus(skuId, CardKeyStatusEnum.RESERVED));
        vo.setAllocatedCount(countByStatus(skuId, CardKeyStatusEnum.ALLOCATED));
        vo.setVoidedCount(countByStatus(skuId, CardKeyStatusEnum.VOIDED));
        return vo;
    }

    @Override
    public void export(CardKeySearchParams params, HttpServletResponse response) {
        params.setStoreId(UserContext.requireNonBlankStoreId());
        if (CharSequenceUtil.isNotBlank(params.getSkuId())) {
            validateSkuForManage(params.getSkuId(), params.getStoreId());
        }
        CardKeyImportSupport.validateTimeRange(params.getCreateTimeStart(), params.getCreateTimeEnd());
        LambdaQueryWrapper<CardKey> wrapper = CardKeyImportSupport.buildListWrapper(params);
        long total = cardKeyMapper.selectCount(wrapper);
        if (total > CardKeyImportSupport.EXPORT_MAX_ROWS) {
            throw new ServiceException(ResultCode.CARD_KEY_EXPORT_LIMIT);
        }
        List<CardKey> list = cardKeyMapper.selectList(wrapper);
        CardKeyImportSupport.export(params, list, cardKeySecretUtil, response);
    }

    @Override
    public void downloadImportTemplate(HttpServletResponse response) {
        CardKeyImportSupport.downloadImportTemplate(response);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public CardKeyImportResultVO importBatch(String skuId, List<CardKeyImportDTO> rows) {
        GoodsSku sku = validateSkuForManage(skuId, UserContext.requireNonBlankStoreId());
        CardKeyImportResultVO result = new CardKeyImportResultVO();
        Set<String> batchCardNos = new HashSet<>();
        List<CardKey> toSave = new ArrayList<>();
        for (CardKeyImportDTO row : rows) {
            String cardNo = row.getCardNo() == null ? "" : row.getCardNo().trim();
            String cardSecret = row.getCardSecret() == null ? "" : row.getCardSecret().trim();
            if (CharSequenceUtil.isBlank(cardNo)) {
                CardKeyImportSupport.addFailRow(result, row.getRow(), cardNo, ResultCode.CARD_KEY_CARD_NO_REQUIRED.message());
                continue;
            }
            if (CharSequenceUtil.isBlank(cardSecret)) {
                CardKeyImportSupport.addFailRow(result, row.getRow(), cardNo, ResultCode.CARD_KEY_CARD_SECRET_REQUIRED.message());
                continue;
            }
            if (!batchCardNos.add(cardNo)) {
                CardKeyImportSupport.addFailRow(result, row.getRow(), cardNo, ResultCode.CARD_KEY_DUPLICATE_CARD_NO.message());
                continue;
            }
            long exists = cardKeyMapper.selectCount(Wrappers.<CardKey>lambdaQuery()
                    .eq(CardKey::getSkuId, sku.getId())
                    .eq(CardKey::getCardNo, cardNo)
                    .eq(CardKey::getDeleteFlag, false));
            if (exists > 0) {
                CardKeyImportSupport.addFailRow(result, row.getRow(), cardNo, ResultCode.CARD_KEY_DUPLICATE_CARD_NO.message());
                continue;
            }
            CardKey cardKey = new CardKey();
            cardKey.setId(SnowFlake.getIdStr());
            cardKey.setSkuId(sku.getId());
            cardKey.setGoodsId(sku.getGoodsId());
            cardKey.setStoreId(sku.getStoreId());
            cardKey.setCardNo(cardNo);
            cardKey.setCardSecret(cardKeySecretUtil.encrypt(cardSecret));
            cardKey.setStatus(CardKeyStatusEnum.UNUSED.name());
            cardKey.setDeleteFlag(false);
            toSave.add(cardKey);
        }
        if (!toSave.isEmpty()) {
            for (CardKey cardKey : toSave) {
                cardKeyMapper.insert(cardKey);
            }
            syncSkuStock(sku.getId());
        }
        result.setSuccessCount(toSave.size());
        result.setFailCount(result.getFailRows().size());
        return result;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void syncSkuStock(String skuId) {
        cardKeyPoolSupport.syncSkuStock(skuId);
    }

    @Override
    public int countUnusedPoolStock(String skuId) {
        return cardKeyPoolSupport.countUnusedPoolStock(skuId);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void allocateByOrder(String orderSn) {
        cardKeyAllocationSupport.allocateByOrder(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void reserveByOrder(String orderSn) {
        eCouponFulfillmentService.reserveByOrder(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void confirmReservationAndComplete(String orderSn) {
        eCouponFulfillmentService.confirmReservationAndComplete(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void releaseReservation(String orderSn) {
        eCouponFulfillmentService.releaseReservation(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void voidOnSystemFailure(String orderSn) {
        cardKeyAllocationSupport.voidOnSystemFailure(orderSn);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void softDeletePoolOnSkuRemove(String skuId) {
        cardKeyPoolSupport.softDeletePoolOnSkuRemove(skuId);
    }

    @Override
    public boolean isGiftECouponOrder(Order order) {
        return CardKeyTradeSupport.isGiftECouponOrder(order);
    }

    @Override
    public boolean isPintuanECouponOrder(Order order) {
        return CardKeyTradeSupport.isPintuanECouponOrder(order);
    }

    @Override
    public boolean isPurchaseTypeOrder(Order order) {
        return CardKeyTradeSupport.isPurchaseTypeOrder(order);
    }

    @Override
    public boolean isECouponFulfillmentEligible(Order order) {
        return CardKeyTradeSupport.isECouponFulfillmentEligible(order);
    }

    @Override
    public boolean isECouponOnlyTrade(TradeDTO tradeDTO) {
        return CardKeyTradeSupport.isECouponOnlyTrade(tradeDTO);
    }

    @Override
    public void normalizeECouponTrade(TradeDTO tradeDTO) {
        CardKeyTradeSupport.normalizeECouponTrade(tradeDTO);
    }

    @Override
    public void validateTradeForECoupon(TradeDTO tradeDTO) {
        CardKeyTradeSupport.validateTradeForECoupon(tradeDTO, storeService, () -> {
            List<cn.lili.modules.order.cart.entity.vo.CartSkuVO> checked = tradeDTO.getCheckedSkuList();
            return (checked != null && !checked.isEmpty() && checked.get(0).getGoodsSku() != null)
                    ? countUnusedPoolStock(checked.get(0).getGoodsSku().getId()) : 0;
        });
    }

    @Override
    public void validateAddToCart(String skuId, Integer num, String cartType) {
        CardKeyTradeSupport.validateAddToCart(skuId, num, cartType, goodsSkuService, storeService, () -> countUnusedPoolStock(skuId));
    }

    @Override
    public void validatePayOrder(Order order) {
        CardKeyTradeSupport.validatePayOrder(order, storeService);
    }

    @Override
    public void enrichOrderDetail(OrderDetailVO orderDetailVO) {
        CardKeyTradeSupport.enrichOrderDetail(cardKeyMapper, orderDetailVO, orderMapper, orderItemService, cardKeySecretUtil);
    }

    @Override
    public List<CardKeyVO> listCardKeyVOByOrderItemSn(String orderItemSn, boolean includeStatus) {
        return CardKeyTradeSupport.listCardKeyVOByOrderItemSn(cardKeyMapper, cardKeySecretUtil, orderItemSn, includeStatus);
    }

    /**
     * 校验待管理卡密对应的SKU归属、商品类型、店铺状态与审核状态
     *
     * @param skuId   SKU ID
     * @param storeId 当前店铺ID
     * @return 校验通过的SKU实体
     */
    private GoodsSku validateSkuForManage(String skuId, String storeId) {
        GoodsSku sku = goodsSkuService.getById(skuId);
        if (sku == null || Boolean.TRUE.equals(sku.getDeleteFlag())) {
            throw new ServiceException(ResultCode.CARD_KEY_SKU_DELETED);
        }
        if (!storeId.equals(sku.getStoreId())) {
            throw new ServiceException(ResultCode.CARD_KEY_STORE_ACCESS_DENIED);
        }
        if (!GoodsTypeEnum.E_COUPON.name().equals(sku.getGoodsType())) {
            throw new ServiceException(ResultCode.CARD_KEY_SKU_NOT_E_COUPON);
        }
        Store store = storeService.getById(storeId);
        if (store != null && StoreStatusEnum.CLOSED.name().equals(store.getStoreDisable())) {
            throw new ServiceException(ResultCode.CARD_KEY_STORE_CLOSED);
        }
        Goods goods = goodsService.getById(sku.getGoodsId());
        if (goods == null || Boolean.TRUE.equals(goods.getDeleteFlag())) {
            throw new ServiceException(ResultCode.CARD_KEY_SKU_DELETED);
        }
        if (GoodsAuthEnum.REFUSE.name().equals(goods.getAuthFlag())) {
            throw new ServiceException(ResultCode.CARD_KEY_GOODS_AUTH_REFUSE);
        }
        return sku;
    }

    /**
     * 按SKU与状态统计未删除卡密数量
     *
     * @param skuId  SKU ID
     * @param status 卡密状态
     * @return 卡密数量
     */
    private int countByStatus(String skuId, CardKeyStatusEnum status) {
        return Math.toIntExact(cardKeyMapper.selectCount(Wrappers.<CardKey>lambdaQuery()
                .eq(CardKey::getSkuId, skuId)
                .eq(CardKey::getStatus, status.name())
                .eq(CardKey::getDeleteFlag, false)));
    }

    /**
     * 将卡密实体转换为商家端展示VO并解密卡密明文
     *
     * @param cardKey 卡密实体
     * @return 卡密池VO
     */
    private CardKeyPoolVO toPoolVO(CardKey cardKey) {
        CardKeyPoolVO vo = new CardKeyPoolVO();
        vo.setId(cardKey.getId());
        vo.setSkuId(cardKey.getSkuId());
        vo.setGoodsId(cardKey.getGoodsId());
        vo.setCardNo(cardKey.getCardNo());
        vo.setCardSecret(cardKeySecretUtil.decrypt(cardKey.getCardSecret()));
        vo.setStatus(cardKey.getStatus());
        vo.setOrderSn(cardKey.getOrderSn());
        vo.setOrderItemSn(cardKey.getOrderItemSn());
        vo.setAllocatedTime(cardKey.getAllocatedTime());
        vo.setCreateTime(cardKey.getCreateTime());
        return vo;
    }

}
