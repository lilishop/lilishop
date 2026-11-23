package cn.lili.modules.goods.support;

import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.mapper.GoodsSkuMapper;
import cn.lili.modules.stock.entity.dto.StockFlowContext;
import cn.lili.modules.stock.entity.enums.StockFlowTypeEnum;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationEvent;
import org.springframework.context.ApplicationEventPublisher;
import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

/**
 * 库存来源及缺货恢复边界测试，确保普通返库、连续加库存不误触发到货提醒。
 * @author Bulbasaur
 * @since 2026-11-22
 */
class GoodsArrivalStockTriggerTest {
    private GoodsSkuMapper mapper;
    private ApplicationEventPublisher publisher;
    private GoodsSkuStockManager manager;
    private GoodsSku sku;

    /** 初始化MyBatis真实字段映射，使更新条件的构造不依赖其他测试执行顺序。 */
    @BeforeAll static void metadata() {
        com.baomidou.mybatisplus.core.metadata.TableInfoHelper.initTableInfo(
                new org.apache.ibatis.builder.MapperBuilderAssistant(new com.baomidou.mybatisplus.core.MybatisConfiguration(), ""), GoodsSku.class);
    }

    /** 使用数据库最新库存模拟，主动入口不依赖陈旧SKU缓存。 */
    @BeforeEach void setUp() {
        mapper = mock(GoodsSkuMapper.class);
        publisher = mock(ApplicationEventPublisher.class);
        manager = new GoodsSkuStockManager(mapper, null, null, null, publisher);
        sku = new GoodsSku(); sku.setId("sku"); sku.setGoodsId("goods"); sku.setQuantity(0);
        sku.setGoodsType("PHYSICAL_GOODS");
        when(mapper.selectOne(any(Wrapper.class))).thenReturn(sku);
        when(mapper.selectById("sku")).thenReturn(sku);
        when(mapper.update(isNull(), any(Wrapper.class))).thenReturn(1);
    }

    /** 主动0到正数变化同步发布到货信号，供同事务持久化。 */
    @Test void activeRestockPublishesArrival() {
        StockFlowContext context = StockFlowContext.of(StockFlowTypeEnum.MANUAL_ADJUST, "batch", "operator", "主动补货");
        context.setArrivalReminder(true);
        manager.updateStock("sku", 5, context);
        ArgumentCaptor<ApplicationEvent> captor = ArgumentCaptor.forClass(ApplicationEvent.class);
        verify(publisher, atLeastOnce()).publishEvent(captor.capture());
        assertThat(captor.getAllValues()).anyMatch(e -> e instanceof GoodsArrivalSignal signal && signal.getSkuId().equals("sku"));
        verify(mapper).selectOne(any(Wrapper.class));
    }

    /** 增量补货使用加库存后的真实值，仍须识别0到正数转换。 */
    @Test void incrementalRestockPublishesArrival() {
        GoodsSku latest = new GoodsSku(); latest.setId("sku"); latest.setQuantity(5);
        when(mapper.increaseStock("sku", 5)).thenReturn(1);
        when(mapper.selectById("sku")).thenReturn(latest);
        StockFlowContext context = StockFlowContext.of(StockFlowTypeEnum.MANUAL_ADJUST, "batch", "operator", "主动补货");
        context.setArrivalReminder(true);
        manager.updateStock("sku", 5, "ADD", context);
        ArgumentCaptor<ApplicationEvent> captor = ArgumentCaptor.forClass(ApplicationEvent.class);
        verify(publisher, atLeastOnce()).publishEvent(captor.capture());
        assertThat(captor.getAllValues()).anyMatch(e -> e instanceof GoodsArrivalSignal);
    }

    /** 有货继续补货只能记台账，不能重复提醒本轮登记。 */
    @Test void additionalStockDoesNotPublishArrival() {
        sku.setQuantity(3);
        StockFlowContext context = StockFlowContext.of(StockFlowTypeEnum.MANUAL_ADJUST, "batch", "operator", "主动补货");
        context.setArrivalReminder(true);
        manager.updateStock("sku", 5, context);
        ArgumentCaptor<ApplicationEvent> captor = ArgumentCaptor.forClass(ApplicationEvent.class);
        verify(publisher).publishEvent(captor.capture());
        assertThat(captor.getValue()).isNotInstanceOf(GoodsArrivalSignal.class);
    }

    /** 订单返库等非主动来源即使0到正数也不发布到货信号。 */
    @Test void ordinaryReturnDoesNotPublishArrival() {
        manager.updateStock("sku", 5, StockFlowContext.of(StockFlowTypeEnum.ORDER_CANCEL, "order", "system", "返库"));
        ArgumentCaptor<ApplicationEvent> captor = ArgumentCaptor.forClass(ApplicationEvent.class);
        verify(publisher).publishEvent(captor.capture());
        assertThat(captor.getValue()).isNotInstanceOf(GoodsArrivalSignal.class);
    }
}
