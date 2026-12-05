package cn.lili.modules.order.cart.render;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.goods.service.CardKeyService;
import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.cart.entity.enums.CartTypeEnum;
import cn.lili.modules.order.cart.entity.enums.RenderStepEnums;
import cn.lili.modules.order.cart.support.CartTradeCacheSupport;
import cn.lili.modules.order.order.entity.dos.Trade;
import cn.lili.modules.order.order.service.TradeService;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.*;

/**
 * 交易构造器渲染链异常传播单元测试。
 * 验证算价步骤发生非业务异常时 Fail-Fast 中止生单，不静默吞异常。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class TradeBuilderTest {

    /**
     * 验证算价步骤抛出非 ServiceException 时立即中止渲染，不调用 TradeService 建单。
     */
    @Test
    void createTradeShouldFailFastWhenRenderStepThrowsUnexpectedException() {
        TradeService tradeService = mock(TradeService.class);
        CartTradeCacheSupport tradeCache = mock(CartTradeCacheSupport.class);
        CardKeyService cardKeyService = mock(CardKeyService.class);
        when(cardKeyService.isECouponOnlyTrade(any())).thenReturn(false);

        AtomicBoolean subsequentStepRan = new AtomicBoolean(false);
        CartRenderStep failingFreightStep = new CartRenderStep() {
            @Override
            public RenderStepEnums step() {
                return RenderStepEnums.SKU_FREIGHT;
            }

            @Override
            public void render(TradeDTO tradeDTO) {
                throw new IllegalStateException("freight service timeout");
            }
        };
        CartRenderStep priceStep = new CartRenderStep() {
            @Override
            public RenderStepEnums step() {
                return RenderStepEnums.CART_PRICE;
            }

            @Override
            public void render(TradeDTO tradeDTO) {
                subsequentStepRan.set(true);
            }
        };

        TradeBuilder builder = new TradeBuilder(
                List.of(failingFreightStep, priceStep),
                tradeService,
                tradeCache,
                cardKeyService
        );
        TradeDTO tradeDTO = new TradeDTO(CartTypeEnum.CART);

        ServiceException ex = assertThrows(ServiceException.class, () -> builder.createTrade(tradeDTO));
        assertEquals(ResultCode.ORDER_ERROR, ex.getResultCode());
        assertFalse(subsequentStepRan.get());
        verify(tradeService, never()).createTrade(any());
    }

    /**
     * 验证渲染步骤抛出业务异常 ServiceException 时原样透传，不被二次包装。
     */
    @Test
    void createTradeShouldRethrowServiceExceptionDirectly() {
        TradeService tradeService = mock(TradeService.class);
        CartTradeCacheSupport tradeCache = mock(CartTradeCacheSupport.class);
        CardKeyService cardKeyService = mock(CardKeyService.class);
        when(cardKeyService.isECouponOnlyTrade(any())).thenReturn(false);

        CartRenderStep checkStep = new CartRenderStep() {
            @Override
            public RenderStepEnums step() {
                return RenderStepEnums.CHECK_DATA;
            }

            @Override
            public void render(TradeDTO tradeDTO) {
                throw new ServiceException(ResultCode.GOODS_NOT_EXIST);
            }
        };

        TradeBuilder builder = new TradeBuilder(
                List.of(checkStep),
                tradeService,
                tradeCache,
                cardKeyService
        );
        TradeDTO tradeDTO = new TradeDTO(CartTypeEnum.CART);

        ServiceException ex = assertThrows(ServiceException.class, () -> builder.createTrade(tradeDTO));
        assertEquals(ResultCode.GOODS_NOT_EXIST, ex.getResultCode());
        verify(tradeService, never()).createTrade(any());
    }

    /**
     * 验证渲染链正常完成后顺利进入建单流程。
     */
    @Test
    void createTradeShouldProceedWhenAllRenderStepsSucceed() {
        TradeService tradeService = mock(TradeService.class);
        CartTradeCacheSupport tradeCache = mock(CartTradeCacheSupport.class);
        CardKeyService cardKeyService = mock(CardKeyService.class);
        when(cardKeyService.isECouponOnlyTrade(any())).thenReturn(false);
        Trade expected = new Trade();
        when(tradeService.createTrade(any())).thenReturn(expected);

        AtomicBoolean rendered = new AtomicBoolean(false);
        CartRenderStep priceStep = new CartRenderStep() {
            @Override
            public RenderStepEnums step() {
                return RenderStepEnums.CART_PRICE;
            }

            @Override
            public void render(TradeDTO tradeDTO) {
                rendered.set(true);
            }
        };

        TradeBuilder builder = new TradeBuilder(
                List.of(priceStep),
                tradeService,
                tradeCache,
                cardKeyService
        );
        TradeDTO tradeDTO = new TradeDTO(CartTypeEnum.CART);

        Trade actual = builder.createTrade(tradeDTO);
        assertSame(expected, actual);
        assertTrue(rendered.get());
        verify(tradeService).createTrade(tradeDTO);
    }
}
