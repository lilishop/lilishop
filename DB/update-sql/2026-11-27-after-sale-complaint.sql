-- 售后投诉关联与处理快照；作者 Bulbasaur；创建日期 2026-11-27。
-- 先选择目标数据库，再在部署服务前执行。重复执行只补缺失列/索引，不修改历史业务数据。
-- 旧投诉的after_sale_sn等新增列保持NULL，继续展示和处理，不根据订单或SKU猜测售后关系。
-- 同一售后未结束投诉由服务事务内的售后行锁和投诉锁定读防重，不依赖订单商品投诉状态。
-- DDL可能隐式提交，整份脚本不能通过单个事务整体回滚。
SET NAMES utf8mb4;

SET @complaint_ddl = IF(NOT EXISTS (
    SELECT 1 FROM information_schema.COLUMNS
    WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_order_complaint' AND COLUMN_NAME = 'after_sale_sn'
), 'ALTER TABLE li_order_complaint ADD COLUMN after_sale_sn varchar(64) NULL COMMENT ''关联li_after_sale.sn，历史订单投诉为空''', 'SELECT 1');
PREPARE complaint_stmt FROM @complaint_ddl;
EXECUTE complaint_stmt;
DEALLOCATE PREPARE complaint_stmt;

SET @complaint_ddl = IF(NOT EXISTS (
    SELECT 1 FROM information_schema.COLUMNS
    WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_order_complaint' AND COLUMN_NAME = 'order_item_sn'
), 'ALTER TABLE li_order_complaint ADD COLUMN order_item_sn varchar(64) NULL COMMENT ''关联li_order_item.sn，由售后单确定''', 'SELECT 1');
PREPARE complaint_stmt FROM @complaint_ddl;
EXECUTE complaint_stmt;
DEALLOCATE PREPARE complaint_stmt;

SET @complaint_ddl = IF(NOT EXISTS (
    SELECT 1 FROM information_schema.COLUMNS
    WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_order_complaint' AND COLUMN_NAME = 'after_sale_status'
), 'ALTER TABLE li_order_complaint ADD COLUMN after_sale_status varchar(32) NULL COMMENT ''发起时状态快照：REFUSE商家拒绝、SELLER_TERMINATION商家终止''', 'SELECT 1');
PREPARE complaint_stmt FROM @complaint_ddl;
EXECUTE complaint_stmt;
DEALLOCATE PREPARE complaint_stmt;

SET @complaint_ddl = IF(NOT EXISTS (
    SELECT 1 FROM information_schema.COLUMNS
    WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_order_complaint' AND COLUMN_NAME = 'after_sale_remark'
), 'ALTER TABLE li_order_complaint ADD COLUMN after_sale_remark text NULL COMMENT ''发起时商家审核或终止意见快照''', 'SELECT 1');
PREPARE complaint_stmt FROM @complaint_ddl;
EXECUTE complaint_stmt;
DEALLOCATE PREPARE complaint_stmt;

SET @complaint_ddl = IF(NOT EXISTS (
    SELECT 1 FROM information_schema.COLUMNS
    WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_order_complaint' AND COLUMN_NAME = 'apply_refund_price'
), 'ALTER TABLE li_order_complaint ADD COLUMN apply_refund_price decimal(18,2) NULL COMMENT ''发起时申请退款金额快照，单位元，不触发退款''', 'SELECT 1');
PREPARE complaint_stmt FROM @complaint_ddl;
EXECUTE complaint_stmt;
DEALLOCATE PREPARE complaint_stmt;

SET @complaint_ddl = IF(NOT EXISTS (
    SELECT 1 FROM information_schema.STATISTICS
    WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_order_complaint' AND INDEX_NAME = 'idx_complaint_after_sale'
), 'ALTER TABLE li_order_complaint ADD INDEX idx_complaint_after_sale (after_sale_sn, complain_status)', 'SELECT 1');
PREPARE complaint_stmt FROM @complaint_ddl;
EXECUTE complaint_stmt;
DEALLOCATE PREPARE complaint_stmt;

-- 验证新增列及索引存在；历史记录不做回填。并发防重需另行通过真实数据库双请求验收。
SHOW COLUMNS FROM li_order_complaint;
SHOW INDEX FROM li_order_complaint;
