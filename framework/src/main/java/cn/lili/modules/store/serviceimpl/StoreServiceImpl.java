package cn.lili.modules.store.serviceimpl;

import cn.hutool.core.date.DateTime;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.common.utils.BeanUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.message.MessageSendCallbackBuilder;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.support.GoodsSkuReadSupport;
import cn.lili.modules.goods.support.GoodsStoreMarketSupport;
import cn.lili.modules.member.entity.dos.Clerk;
import cn.lili.modules.member.entity.dos.FootPrint;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dto.ClerkAddDTO;
import cn.lili.modules.member.entity.dto.CollectionDTO;
import cn.lili.modules.member.mapper.FootprintMapper;
import cn.lili.modules.member.service.ClerkService;
import cn.lili.modules.member.support.MemberAccountSupport;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.entity.dos.StoreDetail;
import cn.lili.modules.store.entity.dto.AdminStoreApplyDTO;
import cn.lili.modules.store.entity.dto.StoreBankDTO;
import cn.lili.modules.store.entity.dto.StoreCompanyDTO;
import cn.lili.modules.store.entity.dto.StoreEditDTO;
import cn.lili.modules.store.entity.dto.StoreOtherInfoDTO;
import cn.lili.modules.store.entity.enums.StoreCommissionModeEnum;
import cn.lili.modules.store.entity.enums.StoreStatusEnum;
import cn.lili.modules.store.entity.vos.StoreSearchParams;
import cn.lili.modules.store.entity.vos.StoreVO;
import cn.lili.modules.store.mapper.StoreMapper;
import cn.lili.modules.store.service.StoreDetailService;
import cn.lili.modules.store.service.StoreService;
import cn.lili.mybatis.util.PageUtil;
import cn.lili.rocketmq.tags.StoreTagsEnum;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * 店铺业务层实现
 * 店主会员读取及开店状态维护复用独立账号组件，避免反向依赖会员业务服务。
 *
 * @author pikachu
 * @since 2020-03-07 16:18:56
 */
@Service
@RequiredArgsConstructor
public class StoreServiceImpl implements StoreService {

    /** 店铺数据访问层 */
    private final StoreMapper storeMapper;
    /** 会员账号支持组件 */
    private final MemberAccountSupport memberAccounts;
    /** 店员服务 */
    private final ClerkService clerkService;
    /** 店铺商品上下架支持组件 */
    private final GoodsStoreMarketSupport storeMarkets;
    /** 商品 SKU 缓存读取支持组件 */
    private final GoodsSkuReadSupport skuReads;
    /** 店铺详情服务 */
    private final StoreDetailService storeDetailService;
    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;
    /** 平台消息发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;
    /** 会员足迹数据访问层 */
    private final FootprintMapper footprintMapper;
    /** 缓存服务 */
    private final Cache<Object> cache;

    @Override
    public Store getById(String id) {
        return storeMapper.selectById(id);
    }

    @Override
    public List<Store> listByIds(Collection<String> ids) {
        if (ids == null || ids.isEmpty()) {
            return Collections.emptyList();
        }
        return storeMapper.selectByIds(ids);
    }

    @Override
    public boolean updateStoreRating(String storeId, String descriptionScore, String deliveryScore, String serviceScore) {
        LambdaUpdateWrapper<Store> lambdaUpdateWrapper = Wrappers.lambdaUpdate();
        lambdaUpdateWrapper.eq(Store::getId, storeId);
        lambdaUpdateWrapper.set(Store::getDescriptionScore, descriptionScore);
        lambdaUpdateWrapper.set(Store::getDeliveryScore, deliveryScore);
        lambdaUpdateWrapper.set(Store::getServiceScore, serviceScore);
        return storeMapper.update(null, lambdaUpdateWrapper) > 0;
    }

    @Override
    public IPage<StoreVO> findByConditionPage(StoreSearchParams storeSearchParams, PageVO page) {
        return storeMapper.getStoreList(PageUtil.initPage(page), storeSearchParams.queryWrapper());
    }

    @Override
    public StoreVO getStoreDetail() {
        AuthUser currentUser = Objects.requireNonNull(UserContext.getCurrentUser());
        StoreVO storeVO = storeMapper.getStoreDetail(currentUser.getStoreId());
        storeVO.setNickName(currentUser.getNickName());
        return storeVO;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Store add(AdminStoreApplyDTO adminStoreApplyDTO) {
        //判断店铺名称是否存在
        if (storeMapper.selectOne(Wrappers.<Store>lambdaQuery()
                .eq(Store::getStoreName, adminStoreApplyDTO.getStoreName())) != null) {
            throw new ServiceException(ResultCode.STORE_NAME_EXIST_ERROR);
        }

        Member member = memberAccounts.getById(adminStoreApplyDTO.getMemberId());
        //判断用户是否存在
        if (member == null) {
            throw new ServiceException(ResultCode.USER_NOT_EXIST);
        }
        //判断是否拥有店铺
        if (Boolean.TRUE.equals(member.getHaveStore())) {
            throw new ServiceException(ResultCode.STORE_APPLY_DOUBLE_ERROR);
        }

        //添加店铺
        Store store = new Store(member, adminStoreApplyDTO);
        storeMapper.insert(store);

        //判断是否存在店铺详情，如果没有则进行新建，如果存在则进行修改
        StoreDetail storeDetail = new StoreDetail(store, adminStoreApplyDTO);
        normalizeAndValidateCommission(storeDetail);
        storeDetailService.save(storeDetail);

        //设置客户-店铺信息
        memberAccounts.markStoreOpened(member.getId(), store.getId());
        return store;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Store edit(StoreEditDTO storeEditDTO) {
        if (storeEditDTO != null) {
            //判断店铺名是否唯一
            Store storeTmp = storeMapper.selectOne(Wrappers.<Store>lambdaQuery()
                    .eq(Store::getStoreName, storeEditDTO.getStoreName()));
            if (storeTmp != null && !CharSequenceUtil.equals(storeTmp.getId(), storeEditDTO.getStoreId())) {
                throw new ServiceException(ResultCode.STORE_NAME_EXIST_ERROR);
            }
            //修改店铺详细信息
            updateStoreDetail(storeEditDTO);
            //修改店铺信息
            return updateStore(storeEditDTO);
        } else {
            throw new ServiceException(ResultCode.STORE_NOT_EXIST);
        }
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean audit(String id, Integer passed) {
        Store store = storeMapper.selectById(id);
        if (store == null) {
            throw new ServiceException(ResultCode.STORE_NOT_EXIST);
        }
        if (passed == 0) {
            store.setStoreDisable(StoreStatusEnum.OPEN.value());
            //修改客户 表示已有店铺
            Member member = memberAccounts.getById(store.getMemberId());
            member.setHaveStore(true);
            member.setStoreId(id);
            memberAccounts.updateStoreOwner(member);
            //创建店员
            ClerkAddDTO clerkAddDTO = new ClerkAddDTO();
            clerkAddDTO.setMemberId(member.getId());
            clerkAddDTO.setIsSuper(true);
            clerkAddDTO.setShopkeeper(true);
            clerkAddDTO.setStoreId(id);
            clerkService.saveClerk(clerkAddDTO);
            //设定商家的结算日
            storeDetailService.updateSettlementDayByStoreId(id, new DateTime());
        } else {
            store.setStoreDisable(StoreStatusEnum.REFUSED.value());
        }
        cache.remove(CachePrefix.STORE.getPrefix() + store.getId());
        return storeMapper.updateById(store) > 0;
    }

    @Override
    public boolean disable(String id) {
        Store store = storeMapper.selectById(id);
        if (store != null) {
            LambdaUpdateWrapper<Store> storeLambdaUpdateWrapper = new LambdaUpdateWrapper<>();
            storeLambdaUpdateWrapper.eq(Store::getId, id);
            storeLambdaUpdateWrapper.set(Store::getStoreDisable, StoreStatusEnum.CLOSED.value());
            boolean update = storeMapper.update(null, storeLambdaUpdateWrapper) > 0;
            //下架所有此店铺商品
            if (update) {
                cache.remove(CachePrefix.STORE.getPrefix() + id);
                storeMarkets.underStoreGoods(id);
            }

            //删除店员token
            clerkService.list(new LambdaQueryWrapper<Clerk>().eq(Clerk::getStoreId, id)).forEach(clerk -> {
                cache.vagueDel(CachePrefix.ACCESS_TOKEN.getPrefix(UserEnums.STORE, clerk.getMemberId()));
                cache.vagueDel(CachePrefix.REFRESH_TOKEN.getPrefix(UserEnums.STORE, clerk.getMemberId()));
            });

            return update;
        }

        throw new ServiceException(ResultCode.STORE_NOT_EXIST);
    }

    @Override
    public boolean enable(String id) {
        Store store = storeMapper.selectById(id);
        if (store != null) {
            store.setStoreDisable(StoreStatusEnum.OPEN.value());
            boolean update = storeMapper.updateById(store) > 0;
            if (update) {
                cache.remove(CachePrefix.STORE.getPrefix() + id);
            }
            return update;
        }
        throw new ServiceException(ResultCode.STORE_NOT_EXIST);
    }

    @Override
    public boolean applyFirstStep(StoreCompanyDTO storeCompanyDTO) {
        //过滤店铺公司信息敏感词
        storeCompanyDTO.setCompanyName(SensitiveWordsHelper.filter(SensitiveFilterScene.STORE, storeCompanyDTO.getCompanyName()));
        storeCompanyDTO.setCompanyAddress(SensitiveWordsHelper.filter(SensitiveFilterScene.STORE, storeCompanyDTO.getCompanyAddress()));
        storeCompanyDTO.setScope(SensitiveWordsHelper.filter(SensitiveFilterScene.STORE, storeCompanyDTO.getScope()));
        storeCompanyDTO.setLegalName(SensitiveWordsHelper.filter(SensitiveFilterScene.STORE, storeCompanyDTO.getLegalName()));
        //获取当前操作的店铺
        Store store = getStoreByMember();

        //店铺为空，则新增店铺
        if (store == null) {
            AuthUser authUser = Objects.requireNonNull(UserContext.getCurrentUser());
            Member member = memberAccounts.getById(authUser.getId());
            //根据客户创建店铺
            store = new Store(member);
            BeanUtil.copyProperties(storeCompanyDTO, store);
            storeMapper.insert(store);
            StoreDetail storeDetail = new StoreDetail();
            storeDetail.setStoreId(store.getId());
            BeanUtil.copyProperties(storeCompanyDTO, storeDetail);
            storeDetail.setCommissionMode(StoreCommissionModeEnum.CATEGORY.name());
            storeDetail.setCommissionRate(null);
            return storeDetailService.save(storeDetail);
        } else {
            //校验店铺状态
            checkStoreStatus(store);
            //复制参数 修改已存在店铺
            BeanUtil.copyProperties(storeCompanyDTO, store);
            storeMapper.updateById(store);
            //判断是否存在店铺详情，如果没有则进行新建，如果存在则进行修改
            StoreDetail storeDetail = storeDetailService.getStoreDetail(store.getId());
            //如果店铺详情为空，则new ，否则复制对象，然后保存即可。
            if (storeDetail == null) {
                storeDetail = new StoreDetail();
                storeDetail.setStoreId(store.getId());
                BeanUtil.copyProperties(storeCompanyDTO, storeDetail);
                storeDetail.setCommissionMode(StoreCommissionModeEnum.CATEGORY.name());
                storeDetail.setCommissionRate(null);
                return storeDetailService.save(storeDetail);
            } else {
                BeanUtil.copyProperties(storeCompanyDTO, storeDetail);
                return storeDetailService.updateById(storeDetail);
            }
        }
    }

    @Override
    public boolean applySecondStep(StoreBankDTO storeBankDTO) {
        //过滤店铺银行信息敏感词
        storeBankDTO.setSettlementBankAccountName(SensitiveWordsHelper.filter(SensitiveFilterScene.STORE, storeBankDTO.getSettlementBankAccountName()));
        storeBankDTO.setSettlementBankBranchName(SensitiveWordsHelper.filter(SensitiveFilterScene.STORE, storeBankDTO.getSettlementBankBranchName()));
        storeBankDTO.setSettlementBankJointName(SensitiveWordsHelper.filter(SensitiveFilterScene.STORE, storeBankDTO.getSettlementBankJointName()));
        //获取当前操作的店铺
        Store store = getStoreByMember();
        //校验店铺状态
        checkStoreStatus(store);
        StoreDetail storeDetail = storeDetailService.getStoreDetail(store.getId());
        //设置店铺的银行信息
        BeanUtil.copyProperties(storeBankDTO, storeDetail);
        return storeDetailService.updateById(storeDetail);
    }

    @Override
    public boolean applyThirdStep(StoreOtherInfoDTO storeOtherInfoDTO) {
        //过滤店铺名称敏感词
        storeOtherInfoDTO.setStoreName(SensitiveWordsHelper.filter(SensitiveFilterScene.STORE, storeOtherInfoDTO.getStoreName()));
        //获取当前操作的店铺
        Store store = getStoreByMember();

        //校验店铺状态
        checkStoreStatus(store);
        BeanUtil.copyProperties(storeOtherInfoDTO, store);

        StoreDetail storeDetail = storeDetailService.getStoreDetail(store.getId());
        //设置店铺的其他信息
        BeanUtil.copyProperties(storeOtherInfoDTO, storeDetail);
        //设置店铺经营范围
        storeDetail.setGoodsManagementCategory(storeOtherInfoDTO.getGoodsManagementCategory());
        //修改店铺详细信息
        storeDetailService.updateById(storeDetail);
        //设置店铺名称,修改店铺信息
        store.setStoreDisable(StoreStatusEnum.APPLYING.name());
        return storeMapper.updateById(store) > 0;
    }

    @Override
    public void updateStoreGoodsNum(String storeId, Long num) {
        //修改店铺商品数量
        storeMapper.update(null, new LambdaUpdateWrapper<Store>()
                .set(Store::getGoodsNum, num)
                .eq(Store::getId, storeId));
    }

    @Override
    public void updateStoreCollectionNum(CollectionDTO collectionDTO) {
        storeMapper.updateCollection(collectionDTO.getId(), collectionDTO.getNum());
    }

    @Override
    public void storeToClerk() {
        //清空店铺信息方便重新导入不会有重复数据
        clerkService.remove(new LambdaQueryWrapper<Clerk>().eq(Clerk::getShopkeeper, true));
        List<Clerk> clerkList = new ArrayList<>();
        //遍历已开启的店铺
        for (Store store : storeMapper.selectList(Wrappers.<Store>lambdaQuery()
                .eq(Store::getDeleteFlag, false)
                .eq(Store::getStoreDisable, StoreStatusEnum.OPEN.name()))) {
            clerkList.add(new Clerk(store));
        }
        clerkService.saveBatch(clerkList);
    }

    @Override
    public List<GoodsSku> getToMemberHistory(String memberId) {
        AuthUser currentUser = UserContext.getCurrentUser();
        List<String> skuIdList = new ArrayList<>();
        for (FootPrint footPrint :
                footprintMapper.selectList(Wrappers.<FootPrint>lambdaQuery()
                        .eq(FootPrint::getStoreId, currentUser.getStoreId())
                        .eq(FootPrint::getMemberId, memberId))) {
            if (footPrint.getSkuId() != null) {
                skuIdList.add(footPrint.getSkuId());
            }
        }
        return skuReads.getGoodsSkuByIdFromCache(skuIdList);
    }

    @Override
    public List<Store> listOpenStores() {
        return storeMapper.selectList(Wrappers.<Store>lambdaQuery()
                .eq(Store::getStoreDisable, StoreStatusEnum.OPEN.name()));
    }

    @Override
    public List<String> listSelfOperatedStoreIds() {
        return storeMapper.selectList(Wrappers.<Store>lambdaQuery()
                        .select(Store::getId)
                        .eq(Store::getSelfOperated, true))
                .stream()
                .map(Store::getId)
                .toList();
    }

    @Override
    public Store getStoreByMemberId(String memberId) {
        if (CharSequenceUtil.isBlank(memberId)) {
            return null;
        }
        return storeMapper.selectOne(Wrappers.<Store>lambdaQuery()
                .eq(Store::getMemberId, memberId)
                .last("limit 1"), false);
    }

    /**
     * 修改店铺基本信息、同步商品店铺信息并发送店铺变更消息
     *
     * @param storeEditDTO 修改店铺信息
     * @return 修改后的店铺实体
     */
    private Store updateStore(StoreEditDTO storeEditDTO) {
        Store store = storeMapper.selectById(storeEditDTO.getStoreId());
        if (store != null) {
            BeanUtil.copyProperties(storeEditDTO, store);
            store.setId(storeEditDTO.getStoreId());
            boolean result = storeMapper.updateById(store) > 0;
            if (result) {
                storeDetailService.updateStoreGoodsInfo(store);
            }
            String destination = messageTopicProperties.getStoreTopic() + ":" + StoreTagsEnum.EDIT_STORE_SETTING.name();
            //发送订单变更mq消息
            liliMessageTemplate.asyncSend(destination, store, MessageSendCallbackBuilder.commonCallback());
        }

        cache.remove(CachePrefix.STORE.getPrefix() + storeEditDTO.getStoreId());
        return store;
    }

    /**
     * 修改店铺详细信息，并在入库前校验与归一化平台佣金配置
     *
     * @param storeEditDTO 修改店铺信息
     */
    private void updateStoreDetail(StoreEditDTO storeEditDTO) {
        StoreDetail storeDetail = new StoreDetail();
        BeanUtil.copyProperties(storeEditDTO, storeDetail);
        normalizeAndValidateCommission(storeDetail);
        storeDetailService.updateByStoreId(storeDetail, storeEditDTO.getStoreId());
    }

    /**
     * 校验并归一化店铺平台佣金配置。
     * 业务规则：
     * 1. commissionMode 为空时默认回退为 CATEGORY（按商品分类），非法枚举值拒绝提交；
     * 2. 选择 STORE（按店铺统一比例）时，commissionRate 必填且必须在 [0, 100] 区间内，最多保留两位小数，允许 0 表示免佣金；
     * 3. 选择 CATEGORY 时统一清空 commissionRate，避免残留无效店铺比例。
     *
     * @param storeDetail 待持久化店铺详情
     */
    private void normalizeAndValidateCommission(StoreDetail storeDetail) {
        StoreCommissionModeEnum mode = StoreCommissionModeEnum.resolveOrNull(storeDetail.getCommissionMode());
        if (mode == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "店铺佣金收取方式不合法");
        }
        storeDetail.setCommissionMode(mode.name());
        if (mode == StoreCommissionModeEnum.CATEGORY) {
            storeDetail.setCommissionRate(null);
            return;
        }
        BigDecimal rate = storeDetail.getCommissionRate();
        if (rate == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "按店铺收取佣金时必须填写店铺佣金比例");
        }
        if (rate.compareTo(BigDecimal.ZERO) < 0 || rate.compareTo(new BigDecimal("100")) > 0) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "店铺佣金比例需在 0 至 100 之间");
        }
        if (rate.stripTrailingZeros().scale() > 2) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "店铺佣金比例最多支持两位小数");
        }
        storeDetail.setCommissionRate(rate.setScale(2, RoundingMode.HALF_UP));
    }

    /**
     * 申请店铺时对店铺状态进行校验判定
     *
     * @param store 店铺
     */
    private void checkStoreStatus(Store store) {
        //如果店铺状态为已开启、已关闭、申请中，则抛出异常
        if (store.getStoreDisable().equals(StoreStatusEnum.OPEN.name())
                || store.getStoreDisable().equals(StoreStatusEnum.CLOSED.name())
                || store.getStoreDisable().equals(StoreStatusEnum.APPLYING.name())
        ) {
            throw new ServiceException(ResultCode.STORE_STATUS_ERROR);
        }
    }

    /**
     * 获取当前登录会员关联的店铺
     *
     * @return 店铺信息
     */
    private Store getStoreByMember() {
        LambdaQueryWrapper<Store> lambdaQueryWrapper = Wrappers.lambdaQuery();
        if (UserContext.getCurrentUser() != null) {
            lambdaQueryWrapper.eq(Store::getMemberId, UserContext.getCurrentUser().getId());
        }
        return storeMapper.selectOne(lambdaQueryWrapper, false);
    }
}
