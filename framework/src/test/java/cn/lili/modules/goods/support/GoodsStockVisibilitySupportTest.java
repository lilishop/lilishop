package cn.lili.modules.goods.support;

import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.service.SettingService;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import org.junit.jupiter.api.Test;
import static org.assertj.core.api.Assertions.*;
import static org.mockito.Mockito.*;

/**
 * 前台库存展示规则测试，覆盖旧配置兼容、开关切换、SKU/多规格SPU条件和预约库存边界。
 * @author Bulbasaur
 * @since 2026-11-23
 */
class GoodsStockVisibilitySupportTest {
    /**
     * 构造商品设置快照。
     * @param json 设置JSON
     * @return 设置实体
     */
    private Setting setting(String json) { var setting=new Setting();setting.setSettingValue(json);return setting; }
    /** 未配置或旧配置不新增过滤，保护既有商城展示。 */
    @Test void missingOrOldConfigDefaultsOff() {
        var settings=mock(SettingService.class);var support=new GoodsStockVisibilitySupport(settings);
        assertThat(support.onlyInStock()).isFalse();
        when(settings.get("GOODS_SETTING")).thenReturn(setting("{\"goodsCheck\":true}"));
        var query=new QueryWrapper<>();support.applySku(query,"gs");assertThat(query.getCustomSqlSegment()).isEmpty();
    }
    /** 普通库存必须大于0，预约商品不会因固定quantity=0被全部隐藏。 */
    @Test void enabledSkuRuleUsesPositiveStockAndAppointmentException() {
        var settings=mock(SettingService.class);when(settings.get("GOODS_SETTING")).thenReturn(setting("{\"onlyInStock\":true}"));
        var query=new QueryWrapper<>();new GoodsStockVisibilitySupport(settings).applySku(query,"gs");
        assertThat(query.getCustomSqlSegment()).contains("gs.goods_type ="," OR ","gs.quantity >");
        assertThat(query.getParamNameValuePairs().values()).contains("APPOINTMENT_GOODS",0);
    }
    /** 保存后读取新的配置快照，不使用额外进程本地缓存造成开关长期不生效。 */
    @Test void changedSettingAffectsFollowingQuery() {
        var settings=mock(SettingService.class);when(settings.get("GOODS_SETTING")).thenReturn(setting("{\"onlyInStock\":\"true\"}"),setting("{\"onlyInStock\":false}"));
        var support=new GoodsStockVisibilitySupport(settings);var first=new QueryWrapper<>();var second=new QueryWrapper<>();
        support.applySku(first,"");support.applySku(second,"");
        assertThat(first.getCustomSqlSegment()).contains("quantity >");assertThat(second.getCustomSqlSegment()).isEmpty();
    }
    /** SPU有货依据是可展示的SKU，不能使用下架规格的数量或仅看不一致的SPU汇总。 */
    @Test void spuRuleRequiresAnActiveInStockSku() {
        var settings=mock(SettingService.class);when(settings.get("GOODS_SETTING")).thenReturn(setting("{\"onlyInStock\":true}"));
        var query=new QueryWrapper<>();new GoodsStockVisibilitySupport(settings).applyGoods(query);
        assertThat(query.getCustomSqlSegment()).contains("EXISTS","visible_sku.goods_id=li_goods.id","visible_sku.market_enable='UPPER'","visible_sku.auth_flag='PASS'","visible_sku.quantity > 0");
    }
    /** 查询别名只能来自内部固定白名单，禁止SQL文本拼接的潜在输入。 */
    @Test void unsupportedAliasIsRejected() {
        var settings=mock(SettingService.class);var support=new GoodsStockVisibilitySupport(settings);
        assertThatThrownBy(()->support.applySku(new QueryWrapper<>(),"gs;DROP TABLE x")).isInstanceOf(IllegalArgumentException.class);
        verifyNoInteractions(settings);
    }
}
