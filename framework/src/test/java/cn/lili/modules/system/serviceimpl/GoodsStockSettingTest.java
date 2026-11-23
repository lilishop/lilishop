package cn.lili.modules.system.serviceimpl;

import cn.hutool.json.JSONUtil;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.Mockito.*;

/**
 * 商品设置保存兼容性测试，防止新开关覆盖原商品审核及未来扩展配置。
 * @author Bulbasaur
 * @since 2026-11-23
 */
class GoodsStockSettingTest {
    /**
     * 保存指定旧配置和新请求，捕获最终入库JSON。
     * @param old 旧JSON
     * @param submitted 提交JSON
     * @return 最终JSON
     */
    private cn.hutool.json.JSONObject save(String old,String submitted) {
        var settings=mock(SettingService.class);var service=new SettingConfigServiceImpl();
        ReflectionTestUtils.setField(service,"settingService",settings);
        if(old!=null){var existing=new Setting();existing.setId("GOODS_SETTING");existing.setSettingValue(old);when(settings.getById("GOODS_SETTING")).thenReturn(existing);}
        service.saveConfig(SettingEnum.GOODS_SETTING,submitted);
        var capture=org.mockito.ArgumentCaptor.forClass(Setting.class);verify(settings).saveUpdate(capture.capture());
        return JSONUtil.parseObj(capture.getValue().getSettingValue());
    }
    /** 只修改开关时保留审核规则和未被当前表单识别的已有字段。 */
    @Test void preservesExistingAuditAndUnknownFields() {
        var json=save("{\"goodsCheck\":true,\"selfOperatedGoodsCheck\":false,\"futureOption\":7}","{\"onlyInStock\":\"true\"}");
        assertThat(json.get("onlyInStock")).isEqualTo(true);assertThat(json.getBool("goodsCheck")).isTrue();
        assertThat(json.getBool("selfOperatedGoodsCheck")).isFalse();assertThat(json.getInt("futureOption")).isEqualTo(7);
    }
    /** 旧版客户端没有新字段时保留运营已开启的规则。 */
    @Test void oldClientCannotResetExistingSwitchByOmission() {
        var json=save("{\"onlyInStock\":true}","{\"goodsCheck\":false}");assertThat(json.get("onlyInStock")).isEqualTo(true);
    }
    /** 初次配置和旧JSON均默认关闭，不需要迁移覆盖业务设置。 */
    @Test void missingFlagDefaultsOff() { assertThat(save(null,"{\"goodsCheck\":true}").get("onlyInStock")).isEqualTo(false); }
    /** 非布尔值不得绕过前端提交，避免意外启用全局过滤。 */
    @Test void rejectsInvalidBooleanInput() {
        for(String value:new String[]{"1","\"yes\"","{}","[]"}){
            assertThatThrownBy(()->save(null,"{\"onlyInStock\":"+value+"}")).isInstanceOf(ServiceException.class);
        }
    }
}
