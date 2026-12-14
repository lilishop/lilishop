package cn.lili.modules.store.serviceimpl;

import cn.hutool.core.date.DateTime;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.BeanUtil;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.message.MessageSendCallbackBuilder;
import cn.lili.modules.goods.entity.dos.Category;
import cn.lili.modules.goods.service.CategoryService;
import cn.lili.modules.goods.support.GoodsStoreMetadataSupport;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.entity.dos.StoreDetail;
import cn.lili.modules.store.entity.enums.StoreCommissionModeEnum;
import cn.lili.modules.store.entity.dto.StoreAfterSaleAddressDTO;
import cn.lili.modules.store.entity.dto.StoreDeliverGoodsAddressDTO;
import cn.lili.modules.store.entity.dto.StoreSettingDTO;
import cn.lili.modules.store.entity.dto.StoreSettlementDay;
import cn.lili.modules.store.entity.vos.StoreBasicInfoVO;
import cn.lili.modules.store.entity.vos.StoreDetailVO;
import cn.lili.modules.store.entity.vos.StoreManagementCategoryVO;
import cn.lili.modules.store.entity.vos.StoreOtherVO;
import cn.lili.modules.store.mapper.StoreDetailMapper;
import cn.lili.modules.store.mapper.StoreMapper;
import cn.lili.modules.store.service.StoreDetailService;
import cn.lili.rocketmq.tags.StoreTagsEnum;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

/**
 * 店铺详细业务层实现
 * 店铺基础读写使用存储层，商品店铺信息同步复用独立组件，不回调店铺或商品业务服务。
 *
 * @author pikachu
 * @since 2020-03-07 16:18:56
 */
@Service
@RequiredArgsConstructor
public class StoreDetailServiceImpl implements StoreDetailService {

    /** 店铺详情数据访问层 */
    private final StoreDetailMapper storeDetailMapper;
    /** 店铺数据访问层 */
    private final StoreMapper storeMapper;
    /** 商品分类服务 */
    private final CategoryService categoryService;
    /** 商品店铺元数据同步支持组件 */
    private final GoodsStoreMetadataSupport goodsStoreMetadata;
    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;
    /** 平台消息发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;
    /** 缓存服务 */
    private final Cache<Object> cache;

    @Override
    public boolean save(StoreDetail storeDetail) {
        return storeDetailMapper.insert(storeDetail) > 0;
    }

    @Override
    public boolean updateById(StoreDetail storeDetail) {
        return storeDetailMapper.updateById(storeDetail) > 0;
    }

    @Override
    public boolean updateByStoreId(StoreDetail storeDetail, String storeId) {
        boolean updated = storeDetailMapper.update(storeDetail, Wrappers.<StoreDetail>lambdaQuery()
                .eq(StoreDetail::getStoreId, storeId)) > 0;
        // 切换回按商品分类抽佣时，显式清空店铺固定比例，避免 MyBatis-Plus 忽略 null 导致旧比例残留
        if (updated && StoreCommissionModeEnum.CATEGORY.name().equals(storeDetail.getCommissionMode())) {
            storeDetailMapper.update(null, Wrappers.<StoreDetail>lambdaUpdate()
                    .eq(StoreDetail::getStoreId, storeId)
                    .set(StoreDetail::getCommissionRate, null));
        }
        return updated;
    }

    @Override
    public boolean updateSettlementDayByStoreId(String storeId, DateTime settlementDay) {
        return storeDetailMapper.update(null, Wrappers.<StoreDetail>lambdaUpdate()
                .eq(StoreDetail::getStoreId, storeId)
                .set(StoreDetail::getSettlementDay, settlementDay)) > 0;
    }

    @Override
    public StoreDetailVO getStoreDetailVO(String storeId) {
        StoreDetailVO storeDetailVO = (StoreDetailVO) cache.get(CachePrefix.STORE.getPrefix() + storeId);
        if (storeDetailVO == null) {
            storeDetailVO = storeDetailMapper.getStoreDetail(storeId);
            cache.put(CachePrefix.STORE.getPrefix() + storeId, storeDetailVO, 7200L);
        }
        return storeDetailVO;
    }

    @Override
    public StoreDetailVO getStoreDetailVOByMemberId(String memberId) {
        return storeDetailMapper.getStoreDetailByMemberId(memberId);
    }

    @Override
    public StoreDetail getStoreDetail(String storeId) {
        return storeDetailMapper.selectOne(Wrappers.<StoreDetail>lambdaQuery()
                .eq(StoreDetail::getStoreId, storeId));
    }

    @Override
    public Boolean editStoreSetting(StoreSettingDTO storeSettingDTO) {
        AuthUser tokenUser = Objects.requireNonNull(UserContext.getCurrentUser());
        //修改店铺
        Store store = storeMapper.selectById(tokenUser.getStoreId());
        BeanUtil.copyProperties(storeSettingDTO, store);
        boolean result = storeMapper.updateById(store) > 0;
        if (result) {
            this.updateStoreGoodsInfo(store);
            this.removeCache(store.getId());
        }
        String destination = messageTopicProperties.getStoreTopic() + ":" + StoreTagsEnum.EDIT_STORE_SETTING.name();
        //发送订单变更mq消息
        liliMessageTemplate.asyncSend(destination, store, MessageSendCallbackBuilder.commonCallback());
        return result;
    }

    @Override
    public void updateStoreGoodsInfo(Store store) {
        goodsStoreMetadata.updateStoreDetail(store);
    }

    @Override
    public Boolean editMerchantEuid(String merchantEuid) {
        AuthUser tokenUser = Objects.requireNonNull(UserContext.getCurrentUser());
        Store store = storeMapper.selectById(tokenUser.getStoreId());
        store.setMerchantEuid(merchantEuid);
        this.removeCache(store.getId());
        return storeMapper.updateById(store) > 0;
    }

    @Override
    public List<StoreSettlementDay> getSettlementStore(int day) {
        return storeDetailMapper.getSettlementStore(day);
    }

    @Override
    public StoreDeliverGoodsAddressDTO getStoreDeliverGoodsAddressDto() {
        String storeId = Objects.requireNonNull(UserContext.requireCurrentStoreId());
        return storeDetailMapper.getStoreDeliverGoodsAddressDto(storeId);
    }

    @Override
    public StoreDeliverGoodsAddressDTO getStoreDeliverGoodsAddressDto(String id) {
        StoreDeliverGoodsAddressDTO storeDeliverGoodsAddressDto = storeDetailMapper.getStoreDeliverGoodsAddressDto(id);
        if (storeDeliverGoodsAddressDto == null) {
            storeDeliverGoodsAddressDto = new StoreDeliverGoodsAddressDTO();
        }
        return storeDeliverGoodsAddressDto;
    }

    @Override
    public boolean editStoreDeliverGoodsAddressDTO(StoreDeliverGoodsAddressDTO storeDeliverGoodsAddressDto) {
        String storeId = Objects.requireNonNull(UserContext.requireCurrentStoreId());
        LambdaUpdateWrapper<StoreDetail> lambdaUpdateWrapper = Wrappers.lambdaUpdate();
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsignorName, storeDeliverGoodsAddressDto.getSalesConsignorName());
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsignorMobile, storeDeliverGoodsAddressDto.getSalesConsignorMobile());
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsignorAddressId, storeDeliverGoodsAddressDto.getSalesConsignorAddressId());
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsignorAddressPath, storeDeliverGoodsAddressDto.getSalesConsignorAddressPath());
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsignorDetail, storeDeliverGoodsAddressDto.getSalesConsignorDetail());
        lambdaUpdateWrapper.eq(StoreDetail::getStoreId, storeId);

        this.removeCache(storeId);
        return storeDetailMapper.update(null, lambdaUpdateWrapper) > 0;
    }

    @Override
    public void updateSettlementDay(String storeId, DateTime dateTime) {
        this.removeCache(storeId);
        storeDetailMapper.updateSettlementDay(storeId, dateTime);
    }

    @Override
    public StoreBasicInfoVO getStoreBasicInfoDTO(String storeId) {
        return storeDetailMapper.getStoreBasicInfoDTO(storeId);
    }

    @Override
    public StoreAfterSaleAddressDTO getStoreAfterSaleAddressDTO() {
        String storeId = UserContext.requireCurrentStoreId();
        return storeDetailMapper.getStoreAfterSaleAddressDTO(storeId);
    }

    @Override
    public StoreAfterSaleAddressDTO getStoreAfterSaleAddressDTO(String id) {
        StoreAfterSaleAddressDTO storeAfterSaleAddressDTO = storeDetailMapper.getStoreAfterSaleAddressDTO(id);
        if (storeAfterSaleAddressDTO == null) {
            storeAfterSaleAddressDTO = new StoreAfterSaleAddressDTO();
        }
        return storeAfterSaleAddressDTO;
    }

    @Override
    public boolean editStoreAfterSaleAddressDTO(StoreAfterSaleAddressDTO storeAfterSaleAddressDTO) {
        String storeId = UserContext.requireCurrentStoreId();
        LambdaUpdateWrapper<StoreDetail> lambdaUpdateWrapper = Wrappers.lambdaUpdate();
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsigneeName, storeAfterSaleAddressDTO.getSalesConsigneeName());
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsigneeAddressId, storeAfterSaleAddressDTO.getSalesConsigneeAddressId());
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsigneeAddressPath, storeAfterSaleAddressDTO.getSalesConsigneeAddressPath());
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsigneeDetail, storeAfterSaleAddressDTO.getSalesConsigneeDetail());
        lambdaUpdateWrapper.set(StoreDetail::getSalesConsigneeMobile, storeAfterSaleAddressDTO.getSalesConsigneeMobile());
        lambdaUpdateWrapper.eq(StoreDetail::getStoreId, storeId);

        this.removeCache(storeId);
        return storeDetailMapper.update(null, lambdaUpdateWrapper) > 0;
    }

    @Override
    public List<StoreManagementCategoryVO> goodsManagementCategory(String storeId) {
        //获取顶部分类列表
        List<Category> categoryList = categoryService.firstCategory();
        //获取店铺信息
        StoreDetail storeDetail = storeDetailMapper.selectOne(Wrappers.<StoreDetail>lambdaQuery()
                .eq(StoreDetail::getStoreId, storeId));
        //获取店铺分类
        String[] storeCategoryList = storeDetail.getGoodsManagementCategory().split(",");
        List<StoreManagementCategoryVO> list = new ArrayList<>();
        for (Category category : categoryList) {
            StoreManagementCategoryVO storeManagementCategoryVO = new StoreManagementCategoryVO(category);
            for (String storeCategory : storeCategoryList) {
                if (storeCategory.equals(category.getId())) {
                    storeManagementCategoryVO.setSelected(true);
                }
            }
            list.add(storeManagementCategoryVO);
        }
        return list;
    }

    @Override
    public StoreOtherVO getStoreOtherVO(String storeId) {
        return storeDetailMapper.getLicencePhoto(storeId);
    }

    /**
     * 删除店铺详情缓存
     *
     * @param storeId 店铺id
     */
    private void removeCache(String storeId) {
        cache.remove(CachePrefix.STORE.getPrefix() + storeId);
    }
}
