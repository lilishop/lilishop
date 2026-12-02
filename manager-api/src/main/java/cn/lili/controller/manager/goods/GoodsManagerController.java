package cn.lili.controller.manager.goods;

import cn.lili.common.aop.annotation.DemoSite;
import cn.lili.common.aop.annotation.PreventDuplicateSubmissions;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.enums.ResultUtil;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsSearchParams;
import cn.lili.modules.goods.entity.dto.GoodsVirtualSalesDTO;
import cn.lili.modules.goods.entity.enums.GoodsAuthEnum;
import cn.lili.modules.goods.entity.enums.GoodsStatusEnum;
import cn.lili.modules.goods.entity.vos.GoodsNumVO;
import cn.lili.modules.goods.entity.vos.GoodsVO;
import cn.lili.modules.goods.service.GoodsArrivalNoticeService;
import cn.lili.modules.goods.service.GoodsService;
import cn.lili.modules.goods.service.GoodsSkuService;
import cn.lili.modules.goods.service.GoodsSearchParamService;
import cn.lili.modules.goods.entity.dto.RebuildStatus;
import com.baomidou.mybatisplus.core.metadata.IPage;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.tags.Tag;
import jakarta.validation.Valid;
import jakarta.validation.constraints.Max;
import jakarta.validation.constraints.Min;
import jakarta.validation.constraints.NotNull;
import jakarta.validation.constraints.NotEmpty;
import lombok.RequiredArgsConstructor;
import org.springframework.validation.annotation.Validated;
import org.springframework.web.bind.annotation.*;

import java.util.List;

/**
 * 管理端,商品管理接口
 *
 * @author pikachu
 * @since 2020-02-23 15:18:56
 */
@RestController
@Validated
@Tag(name = "管理端,商品管理接口")
@RequestMapping("/manager/goods/goods")
@RequiredArgsConstructor
public class GoodsManagerController {

    /** 商品服务 */
    private final GoodsService goodsService;
    /** 商品SKU服务 */
    private final GoodsSkuService goodsSkuService;
    /** 商品搜索参数服务 */
    private final GoodsSearchParamService goodsSearchParamService;
    /** 商品到货提醒服务 */
    private final GoodsArrivalNoticeService arrivalNoticeService;

    /**
     * 后台主动增加普通SKU库存，与商家入口共用库存服务及到货事件规则。
     * @param skuId 规格ID
     * @param quantity 增加的正整数数量
     * @param requestId 同次补货网络重试复用的请求ID
     * @return 操作结果
     */
    @DemoSite
    @Operation(summary = "主动补货并触发到货提醒")
    @PutMapping("/restock/{skuId}")
    public ResultMessage<Object> restock(@PathVariable String skuId, @RequestParam @Min(1) Integer quantity,
                                       @RequestParam @NotEmpty @jakarta.validation.constraints.Size(max = 64) String requestId) {
        var user = cn.lili.common.security.context.UserContext.requireCurrentUser();
        arrivalNoticeService.restock(skuId, quantity, user.getUsername(), requestId);
        return ResultUtil.success();
    }

    @Operation(summary = "分页获取")
    @Parameter(name = "goodsSearchParams", description = "商品查询参数")
    @GetMapping("/list")
    public ResultMessage<IPage<Goods>> getByPage(GoodsSearchParams goodsSearchParams) {
        return ResultUtil.data(goodsService.queryByParams(goodsSearchParams));
    }

    @Operation(summary = "取消商品定时上下架计划")
    @DeleteMapping("/schedule/market/{goodsId}")
    public ResultMessage<Object> cancelSchedule(@PathVariable String goodsId, @RequestParam GoodsStatusEnum status) {
        goodsService.cancelGoodsMarketSchedule(goodsId, status);
        return ResultUtil.success();
    }

    @Operation(summary = "获取商品数量")
    @Parameter(name = "goodsSearchParams", description = "商品查询参数")
    @GetMapping("/goodsNumber")
    public ResultMessage<GoodsNumVO> getGoodsNumVO(GoodsSearchParams goodsSearchParams) {
        return ResultUtil.data(goodsService.getGoodsNumVO(goodsSearchParams));
    }

    @Operation(summary = "分页获取规格列表")
    @Parameter(name = "goodsSearchParams", description = "商品查询参数")
    @GetMapping("/sku/list")
    public ResultMessage<IPage<GoodsSku>> getSkuByPage(GoodsSearchParams goodsSearchParams) {
        goodsSearchParams.setSort("create_time");
        goodsSearchParams.setOrder("desc");
        return ResultUtil.data(goodsSkuService.getGoodsSkuByPage(goodsSearchParams));
    }

    @Operation(summary = "分页获取待审核商品")
    @Parameter(name = "goodsSearchParams", description = "商品查询参数")
    @GetMapping("/auth/list")
    public ResultMessage<IPage<Goods>> getAuthPage(GoodsSearchParams goodsSearchParams) {
        goodsSearchParams.setAuthFlag(GoodsAuthEnum.TOBEAUDITED.name());
        return ResultUtil.data(goodsService.queryByParams(goodsSearchParams));
    }

    @PreventDuplicateSubmissions
    @Operation(description = "管理员审核商品")
    @Parameter(name = "goodsId", description = "商品ID", required = true)
    @Parameter(name = "authFlag", description = "审核结果", required = true)
    @PutMapping("/auth")
    public ResultMessage<Object> auth(@RequestParam List<String> goodsIds, @RequestParam String authFlag) {
        //校验商品是否存在
        if (goodsService.auditGoods(goodsIds, GoodsAuthEnum.valueOf(authFlag))) {
            return ResultUtil.success();
        }
        throw new ServiceException(ResultCode.GOODS_AUTH_ERROR);
    }


    @PreventDuplicateSubmissions
    @Operation(description = "管理员上架商品")
    @Parameter(name = "goodsId", description = "商品ID", required = true)
    @PutMapping("/up")
    public ResultMessage<Object> unpGoods(@RequestParam List<String> goodsId) {
        if (Boolean.TRUE.equals(goodsService.updateGoodsMarketAble(goodsId, GoodsStatusEnum.UPPER, ""))) {
            return ResultUtil.success();
        }
        throw new ServiceException(ResultCode.GOODS_UPPER_ERROR);
    }

    @PreventDuplicateSubmissions
    @Operation(description = "管理员下架商品")
    @Parameter(name = "goodsId", description = "商品ID", required = true)
    @Parameter(name = "reason", description = "下架理由", required = true)

    @PutMapping("/under")
    public ResultMessage<Object> underGoods(@RequestParam List<String> goodsId, @NotEmpty(message = "下架原因不能为空") @RequestParam String reason) {

        if (Boolean.TRUE.equals(goodsService.managerUpdateGoodsMarketAble(goodsId, GoodsStatusEnum.DOWN, reason))) {
            return ResultUtil.success();
        }
        throw new ServiceException(ResultCode.GOODS_UNDER_ERROR);
    }


    @Operation(description = "通过id获取商品详情")
    @Parameter(name = "id", description = "商品ID", required = true)
    @GetMapping("/get/{id}")
    public ResultMessage<GoodsVO> get(@PathVariable String id) {
        GoodsVO goods = goodsService.getGoodsVO(id);
        if (goods == null) {
            return ResultUtil.error(ResultCode.GOODS_NOT_EXIST);
        }
        return ResultUtil.data(goods);
    }

    @PreventDuplicateSubmissions
    @Operation(description = "设置商品虚拟销量")
    @Parameter(name = "skuId", description = "商品规格ID", required = true)
    @Parameter(name = "virtualSales", description = "虚拟销量", required = true)
    @PutMapping("/virtualSales/{skuId}")
    public ResultMessage<Object> updateVirtualSales(@PathVariable String skuId,
                                                    @NotNull(message = "虚拟销量不能为空")
                                                    @Min(value = 0, message = "虚拟销量不能小于0")
                                                    @Max(value = 99999999, message = "虚拟销量不能超过99999999")
                                                    @RequestParam Integer virtualSales) {
        goodsSkuService.updateGoodsSkuVirtualSales(skuId, virtualSales);
        return ResultUtil.success();
    }

    @PreventDuplicateSubmissions
    @Operation(description = "批量设置商品虚拟销量")
    @PutMapping("/virtualSales")
    public ResultMessage<Object> batchUpdateVirtualSales(@Valid @RequestBody GoodsVirtualSalesDTO goodsVirtualSalesDTO) {
        goodsSkuService.batchUpdateGoodsSkuVirtualSales(goodsVirtualSalesDTO.getSkuIds(), goodsVirtualSalesDTO.getVirtualSales());
        return ResultUtil.success();
    }

    /**
     * 异步全量重建：按 li_goods.params 刷 li_goods_search_param，上线切读前 / 数据修复用。
     */
    @DemoSite
    @Operation(summary = "提交商品参数倒排全量重建")
    @PostMapping("/search-param/rebuild")
    public ResultMessage<RebuildStatus> submitSearchParamRebuild() {
        return ResultUtil.data(goodsSearchParamService.submitRebuildAll());
    }

    /**
     * 同步重建单个 SPU 的倒排行；返回写入行数。
     */
    @DemoSite
    @Operation(summary = "重建单个商品的参数倒排")
    @Parameter(name = "goodsId", description = "商品ID", required = true)
    @PostMapping("/search-param/rebuild/{goodsId}")
    public ResultMessage<Integer> rebuildSearchParamByGoodsId(@PathVariable String goodsId) {
        return ResultUtil.data(goodsSearchParamService.rebuildByGoodsId(goodsId));
    }

    /**
     * 查询全量重建进度（已扫描 / 已重建 / 失败 goodsId 等）。
     */
    @DemoSite
    @Operation(summary = "查询商品参数倒排全量重建进度")
    @GetMapping("/search-param/rebuild/status")
    public ResultMessage<RebuildStatus> getSearchParamRebuildStatus() {
        return ResultUtil.data(goodsSearchParamService.getRebuildStatus());
    }

}
