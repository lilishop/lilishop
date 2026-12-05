package cn.lili.controller.manager.order;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.order.order.entity.dos.Receipt;
import cn.lili.modules.order.order.entity.dto.OrderReceiptDTO;
import cn.lili.modules.order.order.entity.dto.ReceiptSearchParams;
import cn.lili.modules.order.order.invoice.ElectronicInvoiceService;
import cn.lili.modules.order.order.service.ReceiptService;
import com.baomidou.mybatisplus.core.metadata.IPage;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.Parameter;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.RestController;

import java.util.Map;

/**
 * 管理端,发票记录接口
 *
 * @author paulG
 * @since 2020/11/17 4:34 下午
 **/
@RestController
@Tag(name = "管理端,发票记录接口")
@RequestMapping("/manager/trade/receipt")
@RequiredArgsConstructor
public class ReceiptManagerController {

    /** 发票服务 */
    private final ReceiptService receiptService;
    /** 电子发票服务 */
    private final ElectronicInvoiceService electronicInvoiceService;


    @Operation(description = "获取发票分页信息")
    @Parameter(name = "searchParams", description = "查询参数")
    @Parameter(name = "pageVO", description = "分页参数")
    @GetMapping
    public ResultMessage<IPage<OrderReceiptDTO>> getPage(ReceiptSearchParams searchParams, PageVO pageVO) {
        return ResultUtil.data(this.receiptService.getReceiptData(searchParams, pageVO));
    }

    @Operation(description = "通过ID获取发票详情")
    @Parameter(name = "id", description = "发票ID", required = true)
    @GetMapping("/get/{id}")
    public ResultMessage<Receipt> getDetail(@PathVariable String id) {
        return ResultUtil.data(this.receiptService.getById(id));
    }

    @Operation(description = "获取电子发票开启状态与开票主体模式")
    @GetMapping("/electronic/mode")
    public ResultMessage<Map<String, Object>> getElectronicInvoiceMode() {
        return ResultUtil.data(this.electronicInvoiceService.getElectronicInvoiceMode());
    }

    @Operation(description = "提交百望电子发票开具申请")
    @Parameter(name = "id", description = "发票ID", required = true)
    @PostMapping("/{id}/electronic/issue")
    public ResultMessage<Receipt> issueElectronicInvoice(@PathVariable String id) {
        return ResultUtil.data(this.electronicInvoiceService.issueElectronicInvoice(id));
    }

    @Operation(description = "重推失败的百望电子发票")
    @Parameter(name = "id", description = "发票ID", required = true)
    @PostMapping("/{id}/electronic/retry")
    public ResultMessage<Receipt> retryElectronicInvoice(@PathVariable String id) {
        return ResultUtil.data(this.electronicInvoiceService.retryElectronicInvoice(id));
    }

    @Operation(description = "百望电子发票快捷冲红")
    @Parameter(name = "id", description = "发票ID", required = true)
    @Parameter(name = "redInvoiceLabel", description = "冲红原因：1-销货退回，2-开票有误，3-服务中止，4-发生销售折让")
    @PostMapping("/{id}/electronic/red")
    public ResultMessage<Receipt> fastRedElectronicInvoice(@PathVariable String id,
                                                           @RequestParam(required = false, defaultValue = "1") String redInvoiceLabel) {
        return ResultUtil.data(this.electronicInvoiceService.fastRedElectronicInvoice(id, redInvoiceLabel));
    }

}
