package cn.lili.controller.goods;

import cn.lili.cache.limit.annotation.LimitPoint;
import cn.lili.cache.limit.enums.LimitTypeEnums;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.goods.entity.vos.GoodsArrivalStateVO;
import cn.lili.modules.goods.service.GoodsArrivalNoticeService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.*;

/**
 * 买家到货登记接口，放在会员鉴权路径下且会员ID始终取当前会话，禁止客户端指定归属。
 * @author Bulbasaur
 * @since 2026-11-22
 */
@RestController
@RequestMapping("/buyer/members/arrival-notice")
@Tag(name = "买家到货提醒")
@RequiredArgsConstructor
public class GoodsArrivalBuyerController {

    /** 商品到货提醒服务 */
    private final GoodsArrivalNoticeService service;

    /**
     * 查询本人登记。
     * @param skuId SKU ID
     * @return 是否已登记
     */
    @GetMapping("/{skuId}")
    @Operation(summary = "查询SKU到货登记状态")
    public ResultMessage<GoodsArrivalStateVO> state(@PathVariable String skuId) {
        return ResultUtil.data(service.state(UserContext.requireCurrentUserId(), skuId));
    }

    /**
     * 创建本人登记。
     * @param skuId SKU ID
     * @return 登记状态
     */
    @LimitPoint(name = "buyer_arrival_notice_register", key = "buyer_arrival_notice_register", period = 60, limit = 20, limitType = LimitTypeEnums.USER)
    @PostMapping("/{skuId}")
    @Operation(summary = "登记SKU到货提醒")
    public ResultMessage<GoodsArrivalStateVO> register(@PathVariable String skuId) {
        return ResultUtil.data(service.register(UserContext.requireCurrentUserId(), skuId));
    }

    /**
     * 幂等取消本人登记。
     * @param skuId SKU ID
     * @return 操作结果
     */
    @DeleteMapping("/{skuId}")
    @Operation(summary = "取消SKU到货提醒")
    public ResultMessage<Object> cancel(@PathVariable String skuId) {
        service.cancel(UserContext.requireCurrentUserId(), skuId);
        return ResultUtil.success();
    }


}
