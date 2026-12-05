package cn.lili.modules.sms.plugin;

import cn.lili.common.exception.ServiceException;
import cn.lili.modules.sms.entity.enums.SmsEnum;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.SmsSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * 短信 SPI 注册工厂单元测试（覆盖第三方扩展发现、配置指纹缓存、淘汰关闭与异常校验）。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class SmsPluginFactoryTest {

    /**
     * 验证可通过 SmsPluginProvider 零入侵接入第三方短信服务商，并在配置变更时自动重建和关闭旧实例。
     */
    @Test
    void smsPluginFactoryShouldDiscoverCustomProviderAndCacheBySettingFingerprint() {
        SettingService settingService = mock(SettingService.class);
        Setting v1 = new Setting();
        v1.setSettingValue("{\"type\":\"TWILIO\",\"extra\":{\"accountSid\":\"AC1\"}}");
        Setting v2 = new Setting();
        v2.setSettingValue("{\"type\":\"TWILIO\",\"extra\":{\"accountSid\":\"AC2\"}}");
        when(settingService.get(SettingEnum.SMS_SETTING.name())).thenReturn(v1, v1, v2);

        AtomicInteger created = new AtomicInteger(0);
        AtomicInteger closed = new AtomicInteger(0);
        SmsPluginProvider twilioProvider = new SmsPluginProvider() {
            @Override
            public String type() {
                return "twilio";
            }

            @Override
            public SmsPlugin create(SmsSetting setting) {
                created.incrementAndGet();
                return new SmsPlugin() {
                    @Override
                    public SmsEnum pluginName() {
                        return null;
                    }

                    @Override
                    public String pluginType() {
                        return "TWILIO";
                    }

                    @Override
                    public void sendSmsCode(String signName, String mobile, Map<String, String> param, String templateCode) {
                    }

                    @Override
                    public void close() {
                        closed.incrementAndGet();
                    }
                };
            }
        };

        List<SmsPluginProvider> providers = new ArrayList<>(BuiltInSmsPluginProviders.defaults());
        providers.add(twilioProvider);
        SmsPluginFactory factory = new SmsPluginFactory(settingService, providers);

        assertTrue(factory.registeredTypes().containsAll(List.of("ALI", "TENCENT", "HUAWEI", "TWILIO")));

        SmsPlugin p1 = factory.smsPlugin();
        SmsPlugin p2 = factory.smsPlugin();
        assertSame(p1, p2);
        assertEquals(1, created.get());
        assertEquals("TWILIO", p1.pluginType());

        SmsPlugin p3 = factory.smsPlugin();
        assertNotSame(p1, p3);
        assertEquals(2, created.get());
        assertEquals(1, closed.get());

        factory.destroy();
        assertEquals(2, closed.get());
    }

    /**
     * 验证未配置短信设置或配置未知短信类型时抛出明确 ServiceException。
     */
    @Test
    void smsPluginFactoryShouldRejectMissingOrUnknownType() {
        SettingService settingService = mock(SettingService.class);
        when(settingService.get(SettingEnum.SMS_SETTING.name())).thenReturn(null);

        SmsPluginFactory factory = new SmsPluginFactory(settingService, BuiltInSmsPluginProviders.defaults());
        assertThrows(ServiceException.class, factory::smsPlugin);

        Setting unknown = new Setting();
        unknown.setSettingValue("{\"type\":\"UNKNOWN_SMS\"}");
        when(settingService.get(SettingEnum.SMS_SETTING.name())).thenReturn(unknown);

        ServiceException ex = assertThrows(ServiceException.class, factory::smsPlugin);
        assertTrue(ex.getMsg().contains("UNKNOWN_SMS"));
    }
}
