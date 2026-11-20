package cn.lili.controller.payment;

import cn.lili.cache.Cache;
import cn.lili.common.exception.GlobalControllerExceptionHandler;
import cn.lili.controller.manager.setting.SettingManagerController;
import cn.lili.modules.goods.mapper.CategoryMapper;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.page.mapper.PageDataMapper;
import cn.lili.modules.page.mapper.ArticleMapper;
import cn.lili.modules.payment.support.PaymentSuccessSettings;
import cn.lili.modules.promotion.mapper.CouponActivityMapper;
import cn.lili.modules.promotion.support.SkuPromotionQuerySupport;
import cn.lili.modules.store.mapper.StoreMapper;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.system.serviceimpl.SettingConfigServiceImpl;
import jakarta.validation.Validation;
import jakarta.validation.ValidatorFactory;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.MediaType;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import java.util.concurrent.atomic.AtomicReference;
import java.util.List;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.*;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.*;

/**
 * 支付成功页通用设置 HTTP 回归，使用真实配置应用服务与校验器验证保存、回读和拒绝非法覆盖。
 * 配置存储使用内存替身，不连接业务数据库，不代表真实数据库及缓存集成测试。
 *
 * @author Bulbasaur
 * @since 2026-11-19
 */
class PaymentSuccessSettingHttpTest {
    private static final String SETTING_KEY = "PAYMENT_SUCCESS_SETTING";
    private static final String SETTING_PATH = "/manager/setting/setting/";
    private final SettingService storage = mock(SettingService.class);
    private final StoreMapper stores = mock(StoreMapper.class);
    private final AtomicReference<Setting> stored = new AtomicReference<>();
    private final ValidatorFactory factory = Validation.buildDefaultValidatorFactory();
    private MockMvc mvc;

    /** 装配真实 Controller、配置服务和校验器，存储替身按值复制以模拟持久化边界。 */
    @BeforeEach
    void setup() {
        when(storage.getById(SETTING_KEY)).thenAnswer(call -> copy(stored.get()));
        when(storage.get(SETTING_KEY)).thenAnswer(call -> copy(stored.get()));
        doAnswer(call -> {
            stored.set(copy(call.getArgument(0)));
            return true;
        }).when(storage).saveUpdate(any(Setting.class));
        var rules = new PaymentSuccessSettings(storage, factory.getValidator(), mock(GoodsSkuMapper.class),
                mock(CategoryMapper.class), stores, mock(PageDataMapper.class),
                mock(CouponActivityMapper.class), mock(SkuPromotionQuerySupport.class), mock(ArticleMapper.class));
        var service = new SettingConfigServiceImpl();
        ReflectionTestUtils.setField(service, "settingService", storage);
        ReflectionTestUtils.setField(service, "paymentSuccessSettings", rules);
        ReflectionTestUtils.setField(service, "cache", mock(Cache.class));
        var controller = new SettingManagerController();
        ReflectionTestUtils.setField(controller, "settingConfigService", service);
        mvc = MockMvcBuilders.standaloneSetup(controller)
                .setControllerAdvice(new GlobalControllerExceptionHandler()).build();
    }

    /** 释放校验器资源。 */
    @AfterEach
    void cleanup() {
        factory.close();
    }

    /**
     * JSON 请求保存后能从同一通用接口回读，未提交字段保留默认值且推广不会意外开启。
     * @throws Exception HTTP 模拟请求失败
     */
    @Test
    void savesAndReadsConfigurationThroughGenericEndpoints() throws Exception {
        mvc.perform(put(SETTING_PATH + "put/" + SETTING_KEY).contentType(MediaType.APPLICATION_JSON)
                        .content("{\"goodsTitle\":\"付款后精选\",\"goodsLimit\":4,\"minimumAmount\":99.90}"))
                .andExpect(status().isOk());
        mvc.perform(get(SETTING_PATH + "get/" + SETTING_KEY))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.result.goodsTitle").value("付款后精选"))
                .andExpect(jsonPath("$.result.goodsLimit").value(4))
                .andExpect(jsonPath("$.result.minimumAmount").doesNotExist())
                .andExpect(jsonPath("$.result.goodsSource").value("AUTO"))
                .andExpect(jsonPath("$.result.promotionEnabled").value(false));
        verify(storage).saveUpdate(any(Setting.class));
    }

    /**
     * 非法展示数量不能借通用接口绕过校验，原有配置必须保留且不发生写入。
     * @throws Exception HTTP 模拟请求失败
     */
    @Test
    void rejectsInvalidUpdateWithoutOverwritingExistingConfiguration() throws Exception {
        var original = new Setting();
        original.setId(SETTING_KEY);
        original.setSettingValue("{\"goodsTitle\":\"已有推荐\",\"goodsLimit\":6}");
        stored.set(original);
        mvc.perform(put(SETTING_PATH + "put/" + SETTING_KEY).contentType(MediaType.APPLICATION_JSON)
                        .content("{\"goodsTitle\":\"错误覆盖\",\"goodsLimit\":99}"))
                .andExpect(status().isBadRequest());
        mvc.perform(get(SETTING_PATH + "get/" + SETTING_KEY))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.result.goodsTitle").value("已有推荐"))
                .andExpect(jsonPath("$.result.goodsLimit").value(6));
        verify(storage, never()).saveUpdate(any());
    }

    /**
     * 多店铺配置经真实HTTP JSON绑定保存后完整回显，清空列表后不再恢复旧范围。
     * @throws Exception HTTP模拟请求失败
     */
    @Test
    void persistsMultipleStoresAndAllowsClearingScope() throws Exception {
        Store one = new Store(); one.setId("one");
        Store two = new Store(); two.setId("two");
        when(stores.selectBatchIds(List.of("one", "two"))).thenReturn(List.of(one, two));
        mvc.perform(put(SETTING_PATH + "put/" + SETTING_KEY).contentType(MediaType.APPLICATION_JSON)
                        .content("{\"storeIds\":[\"one\",\"two\"]}"))
                .andExpect(status().isOk());
        mvc.perform(get(SETTING_PATH + "get/" + SETTING_KEY))
                .andExpect(jsonPath("$.result.storeIds[0]").value("one"))
                .andExpect(jsonPath("$.result.storeIds[1]").value("two"));
        mvc.perform(put(SETTING_PATH + "put/" + SETTING_KEY).contentType(MediaType.APPLICATION_JSON)
                        .content("{\"storeId\":\"one\",\"storeIds\":[]}"))
                .andExpect(status().isOk());
        mvc.perform(get(SETTING_PATH + "get/" + SETTING_KEY))
                .andExpect(jsonPath("$.result.storeIds").isEmpty())
                .andExpect(jsonPath("$.result.storeId").doesNotExist());
    }

    /**
     * 装修固定入口可经通用设置接口保存回读，未知入口不能覆盖已保存目标。
     * @throws Exception HTTP模拟请求失败
     */
    @Test
    void persistsDecorationTargetAndRejectsUnknownEntry() throws Exception {
        String config = "{\"promotionEnabled\":true,\"image\":\"https://example.com/ad.png\",\"startTime\":1,\"endTime\":9223372036854775807,\"targetType\":\"OTHER\",\"targetId\":\"home\"}";
        config = config.replace("\"startTime\":1,", "\"startTime\":" + (System.currentTimeMillis() + 60_000L) + ",");
        mvc.perform(put(SETTING_PATH + "put/" + SETTING_KEY).contentType(MediaType.APPLICATION_JSON).content(config))
                .andExpect(status().isOk());
        mvc.perform(get(SETTING_PATH + "get/" + SETTING_KEY))
                .andExpect(jsonPath("$.result.targetType").value("OTHER"))
                .andExpect(jsonPath("$.result.targetId").value("home"));
        mvc.perform(put(SETTING_PATH + "put/" + SETTING_KEY).contentType(MediaType.APPLICATION_JSON)
                        .content(config.replace("\"home\"", "\"unknown\"")))
                .andExpect(status().isBadRequest());
        mvc.perform(get(SETTING_PATH + "get/" + SETTING_KEY))
                .andExpect(jsonPath("$.result.targetId").value("home"));
        verify(storage, times(1)).saveUpdate(any());
    }

    /**
     * 复制配置避免替身中的共享引用掩盖未持久化时的数据修改。
     * @param source 来源配置，可为空
     * @return 独立副本，来源为空时返回空
     */
    private Setting copy(Setting source) {
        if (source == null) return null;
        var result = new Setting();
        result.setId(source.getId());
        result.setSettingValue(source.getSettingValue());
        return result;
    }
}
