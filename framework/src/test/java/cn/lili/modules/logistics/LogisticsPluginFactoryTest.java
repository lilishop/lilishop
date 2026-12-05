package cn.lili.modules.logistics;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.logistics.entity.dto.LabelOrderDTO;
import cn.lili.modules.logistics.entity.enums.LogisticsEnum;
import cn.lili.modules.order.order.entity.vo.OrderDetailVO;
import cn.lili.modules.system.entity.dos.Logistics;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.LogisticsSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.entity.vo.Traces;
import cn.lili.modules.system.service.SettingService;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 物流 SPI 注册工厂单元测试（覆盖第三方扩展发现、配置指纹缓存、兼容方法与异常校验）。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class LogisticsPluginFactoryTest {

    /**
     * 验证可通过 LogisticsPluginProvider 零入侵接入第三方物流服务，并兼容 filePlugin/logisticsPlugin 调用与缓存淘汰。
     */
    @Test
    void logisticsPluginFactoryShouldDiscoverCustomProviderAndCacheBySettingFingerprint() {
        SettingService settingService = mock(SettingService.class);
        Setting v1 = new Setting();
        v1.setSettingValue("{\"type\":\"SF_DIRECT\",\"extra\":{\"env\":\"sandbox\"}}");
        Setting v2 = new Setting();
        v2.setSettingValue("{\"type\":\"SF_DIRECT\",\"extra\":{\"env\":\"prod\"}}");
        when(settingService.get(SettingEnum.LOGISTICS_SETTING.name())).thenReturn(v1, v1, v2);

        AtomicInteger created = new AtomicInteger(0);
        AtomicInteger closed = new AtomicInteger(0);
        LogisticsPluginProvider sfProvider = new LogisticsPluginProvider() {
            @Override
            public String type() {
                return "sf_direct";
            }

            @Override
            public LogisticsPlugin create(LogisticsSetting setting) {
                created.incrementAndGet();
                return new LogisticsPlugin() {
                    @Override
                    public LogisticsEnum pluginName() {
                        return null;
                    }

                    @Override
                    public String pluginType() {
                        return "SF_DIRECT";
                    }

                    @Override
                    public Traces pollQuery(Logistics logistics, String expNo, String phone) {
                        return null;
                    }

                    @Override
                    public Traces pollMapTrack(Logistics logistics, String expNo, String phone, String from, String to) {
                        return null;
                    }

                    @Override
                    public Map labelOrder(LabelOrderDTO labelOrderDTO) {
                        return Collections.emptyMap();
                    }

                    @Override
                    public String createOrder(OrderDetailVO orderDetailVO) {
                        return "SF1001";
                    }

                    @Override
                    public void close() {
                        closed.incrementAndGet();
                    }
                };
            }
        };

        List<LogisticsPluginProvider> providers = new ArrayList<>(BuiltInLogisticsPluginProviders.defaults());
        providers.add(sfProvider);
        LogisticsPluginFactory factory = new LogisticsPluginFactory(settingService, providers);

        assertTrue(factory.registeredTypes().containsAll(List.of("KDNIAO", "KUAIDI100", "SF_DIRECT")));

        LogisticsPlugin p1 = factory.filePlugin();
        LogisticsPlugin p2 = factory.logisticsPlugin();
        assertSame(p1, p2);
        assertEquals(1, created.get());
        assertEquals("SF_DIRECT", p1.pluginType());

        LogisticsPlugin p3 = factory.logisticsPlugin();
        assertNotSame(p1, p3);
        assertEquals(2, created.get());
        assertEquals(1, closed.get());

        factory.destroy();
        assertEquals(2, closed.get());
    }

    /**
     * 验证未配置物流设置返回 LOGISTICS_NOT_SETTING，未知物流类型返回带说明的 ORDER_LOGISTICS_ERROR。
     */
    @Test
    void logisticsPluginFactoryShouldRejectMissingOrUnknownType() {
        SettingService settingService = mock(SettingService.class);
        when(settingService.get(SettingEnum.LOGISTICS_SETTING.name())).thenReturn(null);

        LogisticsPluginFactory factory = new LogisticsPluginFactory(settingService, BuiltInLogisticsPluginProviders.defaults());
        ServiceException missing = assertThrows(ServiceException.class, factory::filePlugin);
        assertEquals(ResultCode.LOGISTICS_NOT_SETTING, missing.getResultCode());

        Setting unknown = new Setting();
        unknown.setSettingValue("{\"type\":\"UNKNOWN_CARRIER\"}");
        when(settingService.get(SettingEnum.LOGISTICS_SETTING.name())).thenReturn(unknown);

        ServiceException ex = assertThrows(ServiceException.class, factory::logisticsPlugin);
        assertEquals(ResultCode.ORDER_LOGISTICS_ERROR, ex.getResultCode());
        assertTrue(ex.getMsg().contains("UNKNOWN_CARRIER"));
    }
}
