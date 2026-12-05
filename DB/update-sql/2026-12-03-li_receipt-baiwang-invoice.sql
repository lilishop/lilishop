-- ============================================================================
-- 用途：为 li_receipt 表增量扩展百望云电子发票对接字段（兼容存量手动开票记录，可重复执行）
-- 作者：Bulbasaur
-- 日期：2026-12-03
-- 说明：本脚本包含 DDL，MySQL 执行 DDL 会隐式提交，不以单事务整体回滚；不写死库名、不清空业务数据。
-- ============================================================================

DROP PROCEDURE IF EXISTS `sp_add_receipt_baiwang_columns`;
DELIMITER $$
CREATE PROCEDURE `sp_add_receipt_baiwang_columns`()
BEGIN
    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'serial_no'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `serial_no` VARCHAR(64) NULL COMMENT '百望蓝票申请流水号';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'invoice_order_no'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `invoice_order_no` VARCHAR(64) NULL COMMENT '提交百望的蓝票开票单号';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'digit_invoice_no'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `digit_invoice_no` VARCHAR(64) NULL COMMENT '数电发票号码';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'invoice_code'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `invoice_code` VARCHAR(32) NULL COMMENT '传统税控发票代码';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'invoice_no'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `invoice_no` VARCHAR(32) NULL COMMENT '传统税控发票号码';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'ofd_url'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `ofd_url` VARCHAR(500) NULL COMMENT '电子发票OFD文件地址';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'xml_url'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `xml_url` VARCHAR(500) NULL COMMENT '电子发票XML文件地址';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'fail_reason'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `fail_reason` VARCHAR(500) NULL COMMENT '电子发票开具或冲红失败原因';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'red_serial_no'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `red_serial_no` VARCHAR(64) NULL COMMENT '百望红字发票申请流水号';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'red_order_no'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `red_order_no` VARCHAR(64) NULL COMMENT '提交百望的红票开票单号';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND COLUMN_NAME = 'red_pdf_url'
    ) THEN
        ALTER TABLE `li_receipt` ADD COLUMN `red_pdf_url` VARCHAR(500) NULL COMMENT '红字发票PDF下载地址';
    END IF;

    IF NOT EXISTS (
        SELECT 1 FROM INFORMATION_SCHEMA.STATISTICS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_receipt' AND INDEX_NAME = 'idx_li_receipt_serial_no'
    ) THEN
        ALTER TABLE `li_receipt` ADD INDEX `idx_li_receipt_serial_no` (`serial_no`);
    END IF;
END$$
DELIMITER ;

CALL `sp_add_receipt_baiwang_columns`();
DROP PROCEDURE IF EXISTS `sp_add_receipt_baiwang_columns`;
