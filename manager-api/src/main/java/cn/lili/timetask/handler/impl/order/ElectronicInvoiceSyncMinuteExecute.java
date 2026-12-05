package cn.lili.timetask.handler.impl.order;

import cn.lili.modules.order.order.invoice.ElectronicInvoiceService;
import cn.lili.timetask.handler.EveryMinuteExecute;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;

/**
 * 每分钟定时同步百望云电子发票开票结果与红字发票 PDF 链接。
 * 仅在系统设置开启百望电子发票时扫描「开票中」及「已冲红待回填 PDF」记录，单条异常隔离不影响批次。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
@Component
@RequiredArgsConstructor
public class ElectronicInvoiceSyncMinuteExecute implements EveryMinuteExecute {

    /** 电子发票服务 */
    private final ElectronicInvoiceService electronicInvoiceService;

    @Override
    public void execute() {
        electronicInvoiceService.syncPendingElectronicInvoices();
    }
}
