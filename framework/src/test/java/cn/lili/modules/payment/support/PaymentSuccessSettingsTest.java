package cn.lili.modules.payment.support;

import java.math.BigDecimal;
import cn.hutool.json.JSONUtil;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsSkuDTO;
import cn.lili.modules.goods.mapper.CategoryMapper;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.page.mapper.PageDataMapper;
import cn.lili.modules.page.mapper.ArticleMapper;
import cn.lili.modules.promotion.mapper.CouponActivityMapper;
import cn.lili.modules.promotion.support.SkuPromotionQuerySupport;
import cn.lili.modules.store.mapper.StoreMapper;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.system.entity.dto.PaymentSuccessSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.system.serviceimpl.SettingConfigServiceImpl;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import jakarta.validation.Validation;
import jakarta.validation.ValidatorFactory;
import org.junit.jupiter.api.*;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.*;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.*;

import static org.assertj.core.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 支付成功页配置与选品回归，覆盖通用保存校验、旧配置兼容、目标白名单、选品顺序和SPU去重。
 *
 * @author Bulbasaur
 * @since 2026-11-19
 */
@ExtendWith(MockitoExtension.class)
class PaymentSuccessSettingsTest {
    private static final ValidatorFactory FACTORY=Validation.buildDefaultValidatorFactory();
    @Mock private SettingService settings;
    @Mock private GoodsSkuMapper skus;
    @Mock private CategoryMapper categories;
    @Mock private StoreMapper stores;
    @Mock private PageDataMapper pages;
    @Mock private CouponActivityMapper coupons;
    @Mock private SkuPromotionQuerySupport promotions;
    @Mock private ArticleMapper articles;
    private PaymentSuccessSettings support;

    /** 使用真实Bean Validation，数据库和活动依赖使用模拟对象。 */
    @BeforeEach void setup(){support=new PaymentSuccessSettings(settings,FACTORY.getValidator(),skus,categories,stores,pages,coupons,promotions,articles);}
    /** 释放校验器工厂。 */
    @AfterAll static void closeFactory(){FACTORY.close();}

    /** 旧系统没有配置时自动推荐保持开启，推广必须默认关闭。 */
    @Test void preservesDefaultRecommendationWithoutEnablingPromotion(){var config=support.read();assertThat(config.getGoodsEnabled()).isTrue();assertThat(config.getGoodsSource()).isEqualTo("AUTO");assertThat(config.getGoodsLimit()).isEqualTo(12);assertThat(config.getPromotionEnabled()).isFalse();}

    /** 非法数量和来源不能绕过后端校验。 */
    @Test void rejectsInvalidFields(){for(String json:List.of("{\"goodsLimit\":99}","{\"goodsSource\":\"OTHER\"}","{\"goodsEnabled\":null}")){assertThatThrownBy(()->support.normalize(json)).as(json).isInstanceOf(ServiceException.class);}}

    /** 历史金额限制读取和保存时均被忽略，无需迁移或重新保存即可生效。 */
    @Test void ignoresLegacyAmountThresholdOnReadAndSave() {
        var row = new cn.lili.modules.system.entity.dos.Setting();
        row.setSettingValue("{\"minimumAmount\":999999}");
        when(settings.get(SettingEnum.PAYMENT_SUCCESS_SETTING.name())).thenReturn(row);
        assertThat(JSONUtil.parseObj(support.read()).containsKey("minimumAmount")).isFalse();
        assertThat(JSONUtil.parseObj(support.normalize(row.getSettingValue())).containsKey("minimumAmount")).isFalse();
    }

    /** 历史配置中的单渠道、空渠道或空元素不再限制投放，保存时移除废弃渠道字段。 */
    @Test void ignoresLegacyClientRestrictionsOnReadAndSave() {
        for (String clients : List.of("[\"APP\"]", "[]", "null", "[null]")) {
            var row = new cn.lili.modules.system.entity.dos.Setting();
            row.setSettingValue("{\"clients\":" + clients + "}");
            when(settings.get(SettingEnum.PAYMENT_SUCCESS_SETTING.name())).thenReturn(row);
            assertThat(JSONUtil.parseObj(support.read()).containsKey("clients")).isFalse();
            assertThat(JSONUtil.parseObj(support.normalize(row.getSettingValue())).containsKey("clients")).isFalse();
        }
    }

    /** 纯图片推广不再要求备注名称、标题或按钮文案，历史字段保存时被移除且不再下发。 */
    @Test void imageOnlyPromotionDoesNotRequireOrExposeCaptionFields() {
        var json = JSONUtil.createObj().set("promotionEnabled", true)
                .set("image", "https://example.com/promotion.png").set("startTime", System.currentTimeMillis() + 60_000L).set("endTime", Long.MAX_VALUE);
        for (boolean legacy : List.of(false, true)) {
            if (legacy) json.set("promotionName", "旧名称").set("promotionTitle", "旧标题").set("buttonText", "旧按钮");
            var saved = JSONUtil.parseObj(support.normalize(json.toString()));
            assertThat(saved.containsKey("promotionName")).isFalse();
            assertThat(saved.containsKey("promotionTitle")).isFalse();
            assertThat(saved.containsKey("buttonText")).isFalse();
            var target = JSONUtil.parseObj(support.target(saved.toBean(PaymentSuccessSetting.class), false));
            assertThat(target.getStr("image")).isEqualTo("https://example.com/promotion.png");
            assertThat(target.getStr("targetType")).isEqualTo("COUPON_CENTER");
            assertThat(target.containsKey("title")).isFalse();
            assertThat(target.containsKey("buttonText")).isFalse();
        }
    }

    /** 开启手动推荐必须有商品，而关闭推荐允许保留空草稿。 */
    @Test void manualModeNeedsGoodsOnlyWhenEnabled(){assertThatThrownBy(()->support.normalize("{\"goodsSource\":\"MANUAL\"}")).isInstanceOf(ServiceException.class);assertThat(support.normalize("{\"goodsEnabled\":false,\"goodsSource\":\"MANUAL\"}")).isNotBlank();}

    /** 前端传入重复SKU不能重复展示，也不改变原始顺序。 */
    @Test void normalizesDuplicateSkuIdsInOrder(){GoodsSku one=new GoodsSku();one.setId("one");GoodsSku two=new GoodsSku();two.setId("two");when(skus.selectBatchIds(anyCollection())).thenReturn(List.of(two,one));var json=JSONUtil.parseObj(support.normalize("{\"skuIds\":[\"two\",\"one\",\"two\"]}"));assertThat(json.getJSONArray("skuIds").toList(String.class)).containsExactly("two","one");}

    /** 不允许通过图片或目标配置注入脚本和外部网址。 */
    @Test void rejectsUnsafeImageAndTarget(){for(String image:List.of("javascript:alert(1)","relative.png","https://user:secret@example.com/a.png")){assertThatThrownBy(()->support.normalize(JSONUtil.toJsonStr(Map.of("image",image)))).isInstanceOf(ServiceException.class);}assertThatThrownBy(()->support.normalize("{\"targetType\":\"EXTERNAL\"}")).isInstanceOf(ServiceException.class);}

    /** 有效区间必须严格递增，关闭推广也不能保存倒置时间。 */
    @Test void rejectsReversedTimeRange(){assertThatThrownBy(()->support.normalize("{\"startTime\":2000,\"endTime\":1000}")).isInstanceOf(ServiceException.class);}

    /** 新设历史区间和仅指定历史端点的草稿均不得绕过保存校验。 */
    @Test void rejectsNewPastScheduleEvenWhenDisabled() {
        for (String json : List.of("{\"startTime\":1,\"endTime\":9223372036854775807}",
                "{\"endTime\":1}", "{\"startTime\":" + System.currentTimeMillis() + "}")) {
            assertThatThrownBy(() -> support.normalize(json)).isInstanceOf(ServiceException.class)
                    .hasMessageContaining("晚于当前时间");
        }
    }

    /** 新设未来区间可保存，商品预览不受历史活动时间影响。 */
    @Test void allowsFutureScheduleAndHistoricalPreview() {
        String future = JSONUtil.toJsonStr(Map.of("startTime", System.currentTimeMillis() + 60_000L, "endTime", Long.MAX_VALUE));
        assertThat(support.normalize(future)).isNotBlank();
        assertThat(support.normalizePreview("{\"startTime\":1,\"endTime\":2}")).isNotBlank();
    }

    /** 进行中活动可保留原区间更新内容，但不可改成另一个历史开始时间。 */
    @Test void preservesRunningScheduleButRejectsBackdating() {
        var config = new PaymentSuccessSetting();
        config.setPromotionEnabled(true); config.setImage("https://example.com/ad.png");
        config.setStartTime(1L); config.setEndTime(Long.MAX_VALUE);
        var row = new cn.lili.modules.system.entity.dos.Setting();
        row.setSettingValue(JSONUtil.toJsonStr(config));
        when(settings.get(SettingEnum.PAYMENT_SUCCESS_SETTING.name())).thenReturn(row);
        config.setImage("https://example.com/new.png");
        assertThat(support.normalize(JSONUtil.toJsonStr(config))).contains("new.png");
        config.setStartTime(2L);
        assertThatThrownBy(() -> support.normalize(JSONUtil.toJsonStr(config))).hasMessageContaining("晚于当前时间");
    }

    /** 已关闭活动不能以历史区间重新开启，过期活动可原样关闭以停止投放。 */
    @Test void rejectsReactivationAndAllowsDisablingExpiredSchedule() {
        var config = new PaymentSuccessSetting();
        config.setStartTime(1L); config.setEndTime(2L); config.setImage("https://example.com/ad.png");
        var row = new cn.lili.modules.system.entity.dos.Setting(); row.setSettingValue(JSONUtil.toJsonStr(config));
        when(settings.get(SettingEnum.PAYMENT_SUCCESS_SETTING.name())).thenReturn(row);
        config.setPromotionEnabled(true);
        assertThatThrownBy(() -> support.normalize(JSONUtil.toJsonStr(config))).hasMessageContaining("晚于当前时间");
        config.setPromotionEnabled(false);
        assertThat(support.normalize(JSONUtil.toJsonStr(config))).isNotBlank();
    }

    /** 通用保存入口拒绝历史区间，失败时不覆盖配置。 */
    @Test void genericSaveCannotPersistPastSchedule() {
        var service = new SettingConfigServiceImpl();
        ReflectionTestUtils.setField(service, "settingService", settings);
        ReflectionTestUtils.setField(service, "paymentSuccessSettings", support);
        assertThatThrownBy(() -> service.saveConfig(SettingEnum.PAYMENT_SUCCESS_SETTING,
                "{\"startTime\":1,\"endTime\":2}")).hasMessageContaining("晚于当前时间");
        verify(settings, never()).saveUpdate(any());
    }

    /** 通用系统设置入口必须执行同一套业务校验，拒绝非法配置且不持久化。 */
    @Test void genericSettingCannotBypassValidation(){var service=new SettingConfigServiceImpl();ReflectionTestUtils.setField(service,"settingService",settings);ReflectionTestUtils.setField(service,"paymentSuccessSettings",support);assertThatThrownBy(()->service.saveConfig(SettingEnum.PAYMENT_SUCCESS_SETTING,"{\"goodsLimit\":99}")).isInstanceOf(ServiceException.class);verify(settings,never()).saveUpdate(any());}

    /** 手动推荐按运营顺序选择SKU，并将同SPU多个规格去重，不自动补其他商品。 */
    @Test void manualOrderAndSpuDeduplication(){PaymentSuccessSetting config=new PaymentSuccessSetting();config.setGoodsSource("MANUAL");config.setSkuIds(List.of("third","first","second"));GoodsSkuDTO first=sku("first","spu-1"),second=sku("second","spu-1"),third=sku("third","spu-2");Page<GoodsSkuDTO> page=new Page<>();page.setRecords(List.of(first,second,third));when(skus.queryByParams(any(),any())).thenReturn(page);assertThat(support.recommend(config,Set.of())).extracting("id").containsExactly("third","first");}

    /** 已删除配置项保留为失效占位，运营可移除，不应静默丢失配置ID。 */
    @Test void missingSelectionRemainsVisibleToManager(){var row=new cn.lili.modules.system.entity.dos.Setting();row.setSettingValue("{\"skuIds\":[\"deleted\"]}");when(settings.get(SettingEnum.PAYMENT_SUCCESS_SETTING.name())).thenReturn(row);assertThat(support.selectedGoods()).singleElement().satisfies(vo->{assertThat(vo.getId()).isEqualTo("deleted");assertThat(vo.getAvailable()).isFalse();});}

    /** 关闭推荐后不再查询数据库或泄露商品数据。 */
    @Test void disabledRecommendationHasNoQuery(){var config=new PaymentSuccessSetting();config.setGoodsEnabled(false);assertThat(support.recommend(config,Set.of())).isEmpty();verifyNoInteractions(skus,promotions);}

    /** 旧单店铺配置读取及再次保存时转为多选列表，保留原有范围。 */
    @Test void migratesLegacySingleStoreWithoutBroadeningScope() {
        var row = new cn.lili.modules.system.entity.dos.Setting();
        row.setSettingValue("{\"storeId\":\"old-store\"}");
        when(settings.get(SettingEnum.PAYMENT_SUCCESS_SETTING.name())).thenReturn(row);
        assertThat(support.read().getStoreIds()).containsExactly("old-store");
        Store store = new Store(); store.setId("old-store");
        when(stores.selectBatchIds(List.of("old-store"))).thenReturn(List.of(store));
        var saved = JSONUtil.toBean(support.normalize(row.getSettingValue()), PaymentSuccessSetting.class);
        assertThat(saved.getStoreIds()).containsExactly("old-store");
        assertThat(saved.getStoreId()).isNull();
    }

    /** 多选店铺保存前按原顺序去重，所有指定店铺均需存在。 */
    @Test void validatesAndDeduplicatesSelectedStores() {
        Store one = new Store(); one.setId("one");
        Store two = new Store(); two.setId("two");
        when(stores.selectBatchIds(List.of("two", "one"))).thenReturn(List.of(one, two));
        var saved = JSONUtil.toBean(support.normalize("{\"storeIds\":[\"two\",\"one\",\"two\"]}"), PaymentSuccessSetting.class);
        assertThat(saved.getStoreIds()).containsExactly("two", "one");
        assertThatThrownBy(() -> support.normalize("{\"storeIds\":[\"missing\"]}")).isInstanceOf(ServiceException.class);
    }

    /** 空白、空元素和超出最多50家店铺的请求在访问数据库前被拒绝。 */
    @Test void rejectsInvalidStoreScopes() {
        for (String json : List.of("{\"storeIds\":[\"\"]}", "{\"storeIds\":[null]}",
                JSONUtil.toJsonStr(Map.of("storeIds", Collections.nCopies(51, "one"))))) {
            assertThatThrownBy(() -> support.normalize(json)).isInstanceOf(ServiceException.class);
        }
        verifyNoInteractions(stores);
    }

    /** 显式清空多选列表表示全部店铺，不能被残留旧单店铺字段重新限制。 */
    @Test void emptyListOverridesLegacySingleStore() {
        var saved = JSONUtil.toBean(support.normalize("{\"storeId\":\"old-store\",\"storeIds\":[]}"), PaymentSuccessSetting.class);
        assertThat(saved.getStoreIds()).isEmpty();
        assertThat(saved.getStoreId()).isNull();
        when(skus.queryByParams(any(), any())).thenReturn(new Page<GoodsSkuDTO>());
        support.recommend(saved, Set.of());
        verify(skus).queryByParams(any(), argThat(query -> !query.getSqlSegment().contains("gs.store_id IN")));
        verifyNoInteractions(stores);
    }

    /** 自动选品使用参数化IN匹配任一家所选店铺，店铺编号不能进入SQL文本，且SPU去重必须使用非关联子查询避免无goods_id索引时超时。 */
    @Test void automaticRecommendationMatchesAnySelectedStoreWithBoundParameters() {
        var config = new PaymentSuccessSetting();
        config.setStoreIds(List.of("one", "two' OR 1=1 --"));
        when(skus.queryByParams(any(), any())).thenReturn(new Page<GoodsSkuDTO>());
        support.recommend(config, Set.of());
        verify(skus).queryByParams(any(), argThat(query -> {
            var wrapper = (QueryWrapper<GoodsSkuDTO>) query;
            assertThat(wrapper.getSqlSegment())
                    .contains("gs.store_id IN")
                    .contains("GROUP BY candidate.goods_id")
                    .doesNotContain("candidate.goods_id = gs.goods_id")
                    .doesNotContain("two' OR 1=1 --");
            assertThat(wrapper.getParamNameValuePairs().values()).contains("one", "two' OR 1=1 --");
            return true;
        }));
    }

    /** 分类目标必须存在且未删除，保存及买家访问使用同一套规则。 */
    @Test void validatesCategoryTarget() {
        var config = promotionTarget("CATEGORY", "category-1");
        assertThat(support.target(config, true)).isNull();
        var category = new cn.lili.modules.goods.entity.dos.Category();
        category.setId("category-1"); category.setDeleteFlag(false);
        when(categories.selectById("category-1")).thenReturn(category);
        assertThat(support.normalize(JSONUtil.toJsonStr(config))).isNotBlank();
        assertThat(support.target(config, true).getTargetId()).isEqualTo("category-1");
        category.setDeleteFlag(true);
        assertThat(support.target(config, true)).isNull();
    }

    /** 店铺从营业中转为关闭后立即隐藏推广入口，不要求运营重新保存配置。 */
    @Test void closedStoreTargetIsNoLongerAvailable() {
        var config = promotionTarget("STORE", "store-1");
        var store = new Store(); store.setId("store-1"); store.setStoreDisable("OPEN"); store.setDeleteFlag(false);
        when(stores.selectById("store-1")).thenReturn(store);
        assertThat(support.normalize(JSONUtil.toJsonStr(config))).isNotBlank();
        assertThat(support.target(config, true)).isNotNull();
        store.setStoreDisable("CLOSED");
        assertThat(support.target(config, true)).isNull();
        store.setStoreDisable("OPEN"); store.setDeleteFlag(true);
        assertThat(support.target(config, true)).isNull();
    }

    /** 文章只允许公开且未删除的记录，返回文章标题但不下发正文。 */
    @Test void hiddenArticleTargetIsNotExposed() {
        var config = promotionTarget("ARTICLE", "article-1");
        var article = new cn.lili.modules.page.entity.dos.Article();
        article.setId("article-1"); article.setTitle("购物须知"); article.setContent("文章正文"); article.setOpenStatus(true); article.setDeleteFlag(false);
        when(articles.selectById("article-1")).thenReturn(article);
        assertThat(support.normalize(JSONUtil.toJsonStr(config))).isNotBlank();
        var target = support.target(config, true);
        assertThat(target.getTargetName()).isEqualTo("购物须知");
        assertThat(JSONUtil.toJsonStr(target)).doesNotContain("文章正文");
        article.setOpenStatus(false);
        assertThat(support.target(config, true)).isNull();
        article.setOpenStatus(true); article.setDeleteFlag(true);
        assertThat(support.target(config, true)).isNull();
    }

    /**
     * 公共选择器的全部17个固定入口均可保存，并按稳定代码下发，不透传URL。
     * @param code 装修固定入口代码
     */
    @ParameterizedTest
    @ValueSource(strings = {"home", "cart", "order", "user", "userInfo", "afterSale", "myCoupons", "collection", "msg", "merchantEntry", "coupon", "seckill", "group", "sign", "live", "kanjia", "point"})
    void supportsAllFixedDecorationTargets(String code) {
        var config = promotionTarget("OTHER", code);
        assertThat(support.normalize(JSONUtil.toJsonStr(config))).isNotBlank();
        assertThat(support.target(config, true).getTargetId()).isEqualTo(code);
        verifyNoInteractions(skus, categories, stores, articles, pages, coupons);
    }

    /** 任意网址、脚本及未知入口不能借OTHER类型绕过后端白名单。 */
    @Test void rejectsUntrustedOtherTarget() {
        for (String id : List.of("https://example.com", "javascript:alert(1)", "constructor", "__proto__", "unknown")) {
            var config = promotionTarget("OTHER", id);
            assertThat(support.target(config, true)).isNull();
            assertThatThrownBy(() -> support.normalize(JSONUtil.toJsonStr(config))).isInstanceOf(ServiceException.class);
        }
    }

    /**
     * 具体内容目标和固定入口都必须有对应ID，不能以空ID生成不可达链接。
     * @param type 要求ID的目标类型
     */
    @ParameterizedTest
    @ValueSource(strings = {"GOODS", "SPECIAL", "COUPON_PACKAGE", "CATEGORY", "STORE", "ARTICLE", "OTHER"})
    void rejectsMissingTargetId(String type) {
        var config = promotionTarget(type, "");
        assertThat(support.target(config, true)).isNull();
        assertThatThrownBy(() -> support.normalize(JSONUtil.toJsonStr(config))).isInstanceOf(ServiceException.class);
    }

    /** 构建有效推广配置，测试只变更目标，不依赖历史备注、金额或渠道字段。 */
    private PaymentSuccessSetting promotionTarget(String type, String id) {
        var config = new PaymentSuccessSetting();
        config.setPromotionEnabled(true); config.setImage("https://example.com/promotion.png");
        config.setStartTime(System.currentTimeMillis() + 60_000L); config.setEndTime(Long.MAX_VALUE); config.setTargetType(type); config.setTargetId(id);
        return config;
    }

    /** 构建有效SKU数据，成本价不参与返回摘要。 */
    private GoodsSkuDTO sku(String id,String goodsId){var sku=new GoodsSkuDTO();sku.setId(id);sku.setGoodsId(goodsId);sku.setMarketEnable("UPPER");sku.setAuthFlag("PASS");sku.setQuantity(1);sku.setPrice(new BigDecimal("39"));return sku;}
}
