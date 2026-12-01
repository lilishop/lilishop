package cn.lili.modules.goods.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.goods.entity.dos.CardKey;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.enums.CardKeyStatusEnum;
import cn.lili.modules.goods.entity.enums.GoodsAuthEnum;
import cn.lili.modules.goods.entity.enums.GoodsTypeEnum;
import cn.lili.modules.goods.service.GoodsService;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.entity.enums.StoreStatusEnum;
import cn.lili.modules.store.service.StoreService;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.test.util.ReflectionTestUtils;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;

/**
 * 作废 UNUSED 卡密并同步库存。
 *
 * @author Mike
 * @date 2026-08-02
 */
class CardKeyServiceImplVoidCardTest {

    private static final String CARD_ID = "card-1";
    private static final String SKU_ID = "sku-1";
    private static final String STORE_ID = "store-1";

    private CardKeyServiceImpl cardKeyService;
    private cn.lili.modules.goods.mapper.CardKeyMapper cardKeyMapper;
    private GoodsSkuService goodsSkuService;
    private GoodsService goodsService;
    private StoreService storeService;

    /**
     * 初始化当前测试使用的MyBatis-Plus实体元数据。
     */
    @BeforeAll
    static void initEntityCache() {
        MapperBuilderAssistant assistant = new MapperBuilderAssistant(new MybatisConfiguration(), "");
        TableInfoHelper.initTableInfo(assistant, CardKey.class);
    }

    /**
     * 初始化当前用例的模拟依赖及测试数据。
     */
    @BeforeEach
    void setUp() {
        cardKeyMapper = mock(cn.lili.modules.goods.mapper.CardKeyMapper.class);
        goodsSkuService = mock(GoodsSkuService.class);
        goodsService = mock(GoodsService.class);
        storeService = mock(StoreService.class);
        cardKeyService = spy(new CardKeyServiceImpl(
                cardKeyMapper, null, null, null, goodsSkuService, goodsService, storeService, null, null, null));

        org.mockito.Mockito.when(goodsSkuService.getById(SKU_ID)).thenReturn(buildSku());
        org.mockito.Mockito.when(goodsService.getById("goods-1")).thenReturn(buildGoods());
        org.mockito.Mockito.when(storeService.getById(STORE_ID)).thenReturn(buildStore());
        org.mockito.Mockito.when(cardKeyMapper.update(org.mockito.ArgumentMatchers.isNull(), any())).thenReturn(1);
        doNothing().when(cardKeyService).syncSkuStock(SKU_ID);
    }

    /**
     * 验证未使用卡密作废后同步SKU库存。
     */
    @Test
    void voidCardMarksUnusedAsVoidedAndSyncsStock() {
        CardKey cardKey = buildUnusedCard();
        org.mockito.Mockito.when(cardKeyMapper.selectById(CARD_ID)).thenReturn(cardKey);

        try (MockedStatic<UserContext> userContext = mockStatic(UserContext.class, org.mockito.Mockito.CALLS_REAL_METHODS)) {
            userContext.when(UserContext::getCurrentUser).thenReturn(storeUser());

            cardKeyService.voidCard(CARD_ID);

            verify(cardKeyMapper).update(org.mockito.ArgumentMatchers.isNull(), any());
            verify(cardKeyService).syncSkuStock(SKU_ID);
        }
    }

    /**
     * 验证非未使用状态的卡密不能手动作废。
     */
    @Test
    void voidCardRejectsNonUnusedStatus() {
        CardKey cardKey = buildUnusedCard();
        cardKey.setStatus(CardKeyStatusEnum.ALLOCATED.name());
        org.mockito.Mockito.when(cardKeyMapper.selectById(CARD_ID)).thenReturn(cardKey);

        try (MockedStatic<UserContext> userContext = mockStatic(UserContext.class, org.mockito.Mockito.CALLS_REAL_METHODS)) {
            userContext.when(UserContext::getCurrentUser).thenReturn(storeUser());

            ServiceException ex = assertThrows(ServiceException.class, () -> cardKeyService.voidCard(CARD_ID));
            assertThat(ex.getResultCode()).isEqualTo(ResultCode.CARD_KEY_CANNOT_VOID);
        }
    }

    /**
     * 构造测试店铺的商家登录用户。
     *
     * @return 测试店铺的商家登录用户
     */
    private AuthUser storeUser() {
        return AuthUser.builder()
                .id("clerk-1")
                .storeId(STORE_ID)
                .role(UserEnums.STORE)
                .username("merchant")
                .build();
    }

    /**
     * 构造未使用状态的卡密测试记录。
     *
     * @return 未使用状态的卡密测试记录
     */
    private CardKey buildUnusedCard() {
        CardKey cardKey = new CardKey();
        cardKey.setId(CARD_ID);
        cardKey.setSkuId(SKU_ID);
        cardKey.setStoreId(STORE_ID);
        cardKey.setStatus(CardKeyStatusEnum.UNUSED.name());
        cardKey.setDeleteFlag(false);
        return cardKey;
    }

    /**
     * 构造SKU基础测试数据。
     *
     * @return SKU基础测试数据
     */
    private GoodsSku buildSku() {
        GoodsSku sku = new GoodsSku();
        sku.setId(SKU_ID);
        sku.setGoodsId("goods-1");
        sku.setStoreId(STORE_ID);
        sku.setGoodsType(GoodsTypeEnum.E_COUPON.name());
        sku.setDeleteFlag(false);
        return sku;
    }

    /**
     * 构造商品基础测试数据。
     *
     * @return 商品基础测试数据
     */
    private Goods buildGoods() {
        Goods goods = new Goods();
        goods.setId("goods-1");
        goods.setAuthFlag(GoodsAuthEnum.PASS.name());
        goods.setDeleteFlag(false);
        return goods;
    }

    /**
     * 构造店铺基础测试数据。
     *
     * @return 店铺基础测试数据
     */
    private Store buildStore() {
        Store store = new Store();
        store.setId(STORE_ID);
        store.setStoreDisable(StoreStatusEnum.OPEN.name());
        return store;
    }
}
