package cn.lili.modules.store.serviceimpl;

import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.modules.goods.support.GoodsSkuReadSupport;
import cn.lili.modules.goods.support.GoodsStoreMarketSupport;
import cn.lili.modules.member.mapper.FootprintMapper;
import cn.lili.modules.member.service.ClerkService;
import cn.lili.modules.member.support.MemberAccountSupport;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.entity.dos.StoreDetail;
import cn.lili.modules.store.entity.dto.StoreEditDTO;
import cn.lili.modules.store.entity.enums.StoreCommissionModeEnum;
import cn.lili.modules.store.mapper.StoreDetailMapper;
import cn.lili.modules.store.mapper.StoreMapper;
import cn.lili.modules.store.service.StoreDetailService;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.math.BigDecimal;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * 店铺佣金配置服务端校验与归一化单元测试，覆盖合法保存、边界拒绝与切回分类模式清空比例。
 *
 * @author Bulbasaur
 * @since 2026-12-14
 */
@ExtendWith(MockitoExtension.class)
class StoreServiceImplCommissionValidationTest {

    @Mock
    private StoreMapper storeMapper;
    @Mock
    private MemberAccountSupport memberAccounts;
    @Mock
    private ClerkService clerkService;
    @Mock
    private GoodsStoreMarketSupport storeMarkets;
    @Mock
    private GoodsSkuReadSupport skuReads;
    @Mock
    private StoreDetailService storeDetailService;
    @Mock
    private MessageTopicProperties messageTopicProperties;
    @Mock
    private LiliMessageTemplate liliMessageTemplate;
    @Mock
    private FootprintMapper footprintMapper;
    @Mock
    private Cache<Object> cache;

    private StoreServiceImpl storeService;

    /**
     * 初始化店铺服务实例。
     */
    @BeforeEach
    void setUp() {
        storeService = new StoreServiceImpl(
                storeMapper,
                memberAccounts,
                clerkService,
                storeMarkets,
                skuReads,
                storeDetailService,
                messageTopicProperties,
                liliMessageTemplate,
                footprintMapper,
                cache
        );
    }

    /**
     * 编辑店铺配置为 STORE 模式并填写 0%（免佣）或两位小数比例时应通过校验、标准化精度并清缓存。
     */
    @Test
    void editStoreWithValidStoreModeNormalizesRateAndEvictsCache() {
        Store existing = new Store();
        existing.setId("store-1");
        existing.setStoreName("旗舰店");
        when(storeMapper.selectOne(any())).thenReturn(existing);
        when(storeMapper.selectById("store-1")).thenReturn(existing);
        when(storeMapper.updateById(any(Store.class))).thenReturn(1);
        when(messageTopicProperties.getStoreTopic()).thenReturn("store_topic");

        StoreEditDTO dto = buildBaseEditDTO("store-1", "旗舰店");
        dto.setCommissionMode(StoreCommissionModeEnum.STORE.name());
        dto.setCommissionRate(new BigDecimal("0"));

        storeService.edit(dto);

        ArgumentCaptor<StoreDetail> detailCaptor = ArgumentCaptor.forClass(StoreDetail.class);
        verify(storeDetailService).updateByStoreId(detailCaptor.capture(), eq("store-1"));
        assertThat(detailCaptor.getValue().getCommissionMode()).isEqualTo("STORE");
        assertThat(detailCaptor.getValue().getCommissionRate()).isEqualByComparingTo("0.00");
        assertThat(detailCaptor.getValue().getCommissionRate().scale()).isEqualTo(2);
        verify(cache).remove(CachePrefix.STORE.getPrefix() + "store-1");
    }

    /**
     * 切换回 CATEGORY 模式时，应显式清空传入的 commissionRate 避免旧店铺比例残留。
     */
    @Test
    void editStoreSwitchToCategoryClearsCommissionRate() {
        Store existing = new Store();
        existing.setId("store-2");
        existing.setStoreName("自营店");
        when(storeMapper.selectOne(any())).thenReturn(existing);
        when(storeMapper.selectById("store-2")).thenReturn(existing);
        when(storeMapper.updateById(any(Store.class))).thenReturn(1);
        when(messageTopicProperties.getStoreTopic()).thenReturn("store_topic");

        StoreEditDTO dto = buildBaseEditDTO("store-2", "自营店");
        dto.setCommissionMode(StoreCommissionModeEnum.CATEGORY.name());
        dto.setCommissionRate(new BigDecimal("8.50"));

        storeService.edit(dto);

        ArgumentCaptor<StoreDetail> detailCaptor = ArgumentCaptor.forClass(StoreDetail.class);
        verify(storeDetailService).updateByStoreId(detailCaptor.capture(), eq("store-2"));
        assertThat(detailCaptor.getValue().getCommissionMode()).isEqualTo("CATEGORY");
        assertThat(detailCaptor.getValue().getCommissionRate()).isNull();
    }

    /**
     * STORE 模式下缺少比例、超出 [0,100]、超过两位小数或非法模式均应拒绝。
     */
    @Test
    void editStoreRejectsInvalidCommissionConfigurations() {
        when(storeMapper.selectOne(any())).thenReturn(null);

        StoreEditDTO missingRate = buildBaseEditDTO("store-3", "测试店");
        missingRate.setCommissionMode("STORE");
        missingRate.setCommissionRate(null);
        assertThatThrownBy(() -> storeService.edit(missingRate))
                .isInstanceOf(ServiceException.class);

        StoreEditDTO negativeRate = buildBaseEditDTO("store-3", "测试店");
        negativeRate.setCommissionMode("STORE");
        negativeRate.setCommissionRate(new BigDecimal("-0.01"));
        assertThatThrownBy(() -> storeService.edit(negativeRate))
                .isInstanceOf(ServiceException.class);

        StoreEditDTO overHundredRate = buildBaseEditDTO("store-3", "测试店");
        overHundredRate.setCommissionMode("STORE");
        overHundredRate.setCommissionRate(new BigDecimal("100.01"));
        assertThatThrownBy(() -> storeService.edit(overHundredRate))
                .isInstanceOf(ServiceException.class);

        StoreEditDTO tooManyDecimals = buildBaseEditDTO("store-3", "测试店");
        tooManyDecimals.setCommissionMode("STORE");
        tooManyDecimals.setCommissionRate(new BigDecimal("5.125"));
        assertThatThrownBy(() -> storeService.edit(tooManyDecimals))
                .isInstanceOf(ServiceException.class);

        StoreEditDTO invalidMode = buildBaseEditDTO("store-3", "测试店");
        invalidMode.setCommissionMode("INVALID_MODE");
        assertThatThrownBy(() -> storeService.edit(invalidMode))
                .isInstanceOf(ServiceException.class);
    }

    /**
     * StoreDetailServiceImpl.updateByStoreId 在切换为 CATEGORY 模式时，应显式触发置空 commission_rate 的更新语句。
     */
    @Test
    void storeDetailUpdateByStoreIdExplicitlyClearsCommissionRateForCategoryMode() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), ""), StoreDetail.class);
        StoreDetailMapper storeDetailMapper = mock(StoreDetailMapper.class);
        when(storeDetailMapper.update(any(StoreDetail.class), any())).thenReturn(1);
        StoreDetailServiceImpl detailService = new StoreDetailServiceImpl(
                storeDetailMapper, storeMapper, null, null, messageTopicProperties, liliMessageTemplate, cache
        );

        StoreDetail detail = new StoreDetail();
        detail.setCommissionMode(StoreCommissionModeEnum.CATEGORY.name());
        detail.setCommissionRate(null);

        boolean result = detailService.updateByStoreId(detail, "store-9");

        assertThat(result).isTrue();
        verify(storeDetailMapper).update(eq(detail), any());
        verify(storeDetailMapper).update(isNull(), any());
    }

    /**
     * 构造基础店铺编辑入参对象。
     *
     * @param storeId   店铺 ID
     * @param storeName 店铺名称
     * @return 店铺编辑 DTO
     */
    private StoreEditDTO buildBaseEditDTO(String storeId, String storeName) {
        StoreEditDTO dto = new StoreEditDTO();
        dto.setStoreId(storeId);
        dto.setStoreName(storeName);
        return dto;
    }
}
