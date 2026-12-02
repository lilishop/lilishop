package cn.lili.controller.manager.promotion;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.search.PromotionGoodsSearchParams;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.promotion.service.PromotionService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.List;
import java.util.Map;

/**
 * 管理端,促销接口
 *
 * @author paulG
 * @since 2021/2/2
 **/
@RestController
@Tag(name = "管理端,促销接口")
@RequestMapping("/manager/promotion/promotion")
@RequiredArgsConstructor
public class PromotionManagerController {

    /** 促销活动服务 */
    private final PromotionService promotionService;

    /** 促销商品服务 */
    private final PromotionGoodsService promotionGoodsService;

    @Operation(summary = "获取当前进行中的促销活动")
    @Parameter(name = "promotionId", description = "促销活动ID", required = true)
    @GetMapping("/current")
    public ResultMessage<Map<String, List<PromotionGoods>>> getCurrentPromotion() {
        Map<String, List<PromotionGoods>> currentPromotion = promotionService.getCurrentPromotion();
        return ResultUtil.data(currentPromotion);
    }

    @Operation(summary = "获取当前进行中的促销活动商品")
    @Parameter(name = "promotionId", description = "促销活动ID", required = true)
    @Parameter(name = "promotionType", description = "促销活动类型", required = true)
    @Parameter(name = "page", description = "分页参数", required = true)
    @GetMapping("/{promotionId}/goods")
    public ResultMessage<IPage<PromotionGoods>> getPromotionGoods(@PathVariable String promotionId, String promotionType, PageVO pageVO) {
        PromotionGoodsSearchParams searchParams = new PromotionGoodsSearchParams();
        searchParams.setPromotionId(promotionId);
        searchParams.setPromotionType(promotionType);
        searchParams.setPromotionStatus(PromotionsStatusEnum.START.name());
        IPage<PromotionGoods> promotionGoods = promotionGoodsService.pageFindAll(searchParams, pageVO);
        return ResultUtil.data(promotionGoods);
    }


}
