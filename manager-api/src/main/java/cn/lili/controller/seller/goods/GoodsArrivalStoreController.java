package cn.lili.controller.seller.goods;

import cn.lili.common.aop.annotation.DemoSite;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.goods.entity.dto.GoodsArrivalSearchParams;
import cn.lili.modules.goods.entity.vos.GoodsArrivalSummaryVO;
import cn.lili.modules.goods.entity.vos.GoodsArrivalRecordVO;
import cn.lili.modules.goods.service.GoodsArrivalManagementService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import jakarta.validation.Valid;
import jakarta.validation.constraints.Min;
import jakarta.validation.constraints.NotBlank;
import jakarta.validation.constraints.Size;
import lombok.RequiredArgsConstructor;
import org.springframework.validation.annotation.Validated;
import org.springframework.web.bind.annotation.*;

/**
 * 商家后台缺货登记入口，店铺ID仅从登录会话获取，查询与补货均在服务层限定当前店铺。
 * @author Bulbasaur
 * @since 2026-11-23
 */
@RestController
@Validated
@Tag(name = "商家后台缺货登记")
@RequestMapping("/store/goods/arrival-notice")
@RequiredArgsConstructor
public class GoodsArrivalStoreController {

    /** 缺货登记管理服务 */
    private final GoodsArrivalManagementService service;

    /**
     * 查询本店SKU汇总。
     * @param query 客户端筛选
     * @return 当前店铺分页
     */
    @GetMapping
    @Operation(summary = "本店缺货登记SKU汇总")
    public ResultMessage<IPage<GoodsArrivalSummaryVO>> summary(@Valid GoodsArrivalSearchParams query) {
        return ResultUtil.data(service.storeSummary(query, UserContext.requireCurrentStoreId()));
    }
    /**
     * 查询本店SKU通知记录。
     * @param skuId SKU ID
     * @param query 状态分页
     * @return 脱敏分页
     */
    @GetMapping("/{skuId}/records")
    @Operation(summary = "本店缺货登记通知结果")
    public ResultMessage<IPage<GoodsArrivalRecordVO>> records(@PathVariable @Size(max=64) String skuId, @Valid GoodsArrivalSearchParams query) {
        query.setSkuId(skuId);
        return ResultUtil.data(service.storeRecords(query, UserContext.requireCurrentStoreId()));
    }
    /**
     * 为本店SKU主动补货。
     * @param skuId SKU ID
     * @param quantity 增加数量
     * @param requestId 幂等请求ID
     * @return 操作结果
     */
    @DemoSite
    @PutMapping("/restock/{skuId}")
    @Operation(summary = "本店缺货登记商品主动补货")
    public ResultMessage<Object> restock(@PathVariable String skuId, @RequestParam @Min(1) Integer quantity,
                                       @RequestParam @NotBlank @Size(max=64) String requestId) {
        var user = UserContext.requireCurrentUser();
        service.storeRestock(skuId, quantity, requestId, user.getStoreId(), user.getUsername());
        return ResultUtil.success();
    }

}
