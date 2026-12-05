package cn.lili.modules.order.order.invoice;

import cn.lili.modules.order.order.entity.dos.Receipt;

import java.util.Map;

/**
 * 电子发票业务编排服务接口，封装百望云蓝票开具、结果查询同步、失败重推及快捷冲红流程。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
public interface ElectronicInvoiceService {

    /**
     * 获取当前电子发票启用状态与开票主体模式（不含任何密钥敏感字段，供前端控制按钮显隐）。
     *
     * @return 包含 enabled、issuerMode 的脱敏配置
     */
    Map<String, Object> getElectronicInvoiceMode();

    /**
     * 校验当前配置是否允许商家端执行电子发票操作；若配置为 PLATFORM（平台开票）则拒绝。
     */
    void assertStoreCanOperateElectronicInvoice();

    /**
     * 提交百望电子发票蓝票开具申请，成功后将发票状态更新为「开票中」并记录申请流水号。
     *
     * @param receiptId 发票主键ID，对应 li_receipt.id
     * @return 更新后的发票记录
     */
    Receipt issueElectronicInvoice(String receiptId);

    /**
     * 主动向百望查询电子发票开票结果并同步本地状态、数电号码及 PDF/OFD/XML 下载地址。
     *
     * @param receiptId 发票主键ID，对应 li_receipt.id
     * @return 同步后的发票记录
     */
    Receipt syncElectronicInvoiceResult(String receiptId);

    /**
     * 定时任务批量同步「开票中」的蓝票及「已冲红待回填 PDF」的红票结果（单次有界批次，单条异常隔离）。
     *
     * @return 本次实际处理的记录数
     */
    int syncPendingElectronicInvoices();

    /**
     * 对开票失败的电子发票发起百望失败重推开具。
     *
     * @param receiptId 发票主键ID，对应 li_receipt.id
     * @return 更新后的发票记录
     */
    Receipt retryElectronicInvoice(String receiptId);

    /**
     * 对已开具成功的百望电子发票发起全额快捷冲红。
     *
     * @param receiptId       发票主键ID，对应 li_receipt.id
     * @param redInvoiceLabel 冲红原因编码：1-销货退回，2-开票有误，3-服务中止，4-发生销售折让（为空默认 1）
     * @return 更新后的发票记录
     */
    Receipt fastRedElectronicInvoice(String receiptId, String redInvoiceLabel);
}
