-- 核心业务表及高频查询表二级索引补齐、冗余索引瘦身与金额列精度规范脚本（补齐 46 张表 69 个普通索引，清理 11 个左前缀冗余普通索引，修正 3 个 double 金额列为 decimal(18,2)）。
-- @author Bulbasaur
-- @since 2026-11-27
-- MySQL 8；执行前请先选择目标业务库，脚本不写死库名、不增加 USE、不修改表数据或角色权限。
-- 通过 information_schema.STATISTICS 判断索引是否已存在，支持重复执行。
-- ALTER TABLE ADD INDEX 为 DDL，MySQL 可能隐式提交，不承诺整份脚本事务整体回滚。

DELIMITER //
DROP PROCEDURE IF EXISTS add_index_if_not_exists_20261127//
CREATE PROCEDURE add_index_if_not_exists_20261127(
    IN p_table VARCHAR(64),
    IN p_index VARCHAR(64),
    IN p_cols VARCHAR(255)
)
BEGIN
    IF EXISTS (
        SELECT 1 FROM information_schema.TABLES
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = p_table
    ) AND NOT EXISTS (
        SELECT 1 FROM information_schema.STATISTICS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = p_table AND INDEX_NAME = p_index
    ) THEN
        SET @ddl = CONCAT('ALTER TABLE `', p_table, '` ADD INDEX `', p_index, '` (', p_cols, ')');
        PREPARE stmt FROM @ddl;
        EXECUTE stmt;
        DEALLOCATE PREPARE stmt;
    END IF;
END//

-- ==================== P0：核心交易 / 商品 / 登录 / 资产链路（11 张表，20 个索引） ====================
CALL add_index_if_not_exists_20261127('li_order', 'idx_order_sn', '`sn`')//
CALL add_index_if_not_exists_20261127('li_order', 'idx_order_trade_sn', '`trade_sn`')//
CALL add_index_if_not_exists_20261127('li_order', 'idx_order_member_create', '`member_id`, `create_time`')//
CALL add_index_if_not_exists_20261127('li_order', 'idx_order_store_create', '`store_id`, `create_time`')//

CALL add_index_if_not_exists_20261127('li_order_item', 'idx_order_item_sn', '`sn`')//
CALL add_index_if_not_exists_20261127('li_order_item', 'idx_order_item_trade_sn', '`trade_sn`')//

CALL add_index_if_not_exists_20261127('li_trade', 'idx_trade_sn', '`sn`')//
CALL add_index_if_not_exists_20261127('li_trade', 'idx_trade_member_id', '`member_id`')//

CALL add_index_if_not_exists_20261127('li_goods_sku', 'idx_goods_sku_goods_id', '`goods_id`')//
CALL add_index_if_not_exists_20261127('li_goods_sku', 'idx_goods_sku_store_id', '`store_id`')//

CALL add_index_if_not_exists_20261127('li_goods_gallery', 'idx_goods_gallery_goods_id', '`goods_id`')//

CALL add_index_if_not_exists_20261127('li_after_sale', 'idx_after_sale_sn', '`sn`')//
CALL add_index_if_not_exists_20261127('li_after_sale', 'idx_after_sale_order_sn', '`order_sn`')//

CALL add_index_if_not_exists_20261127('li_member_coupon', 'idx_member_coupon_member_status', '`member_id`, `member_coupon_status`')//
CALL add_index_if_not_exists_20261127('li_member_coupon', 'idx_member_coupon_coupon_id', '`coupon_id`')//

CALL add_index_if_not_exists_20261127('li_connect', 'idx_connect_union', '`union_id`, `union_type`')//
CALL add_index_if_not_exists_20261127('li_connect', 'idx_connect_user_id', '`user_id`')//

CALL add_index_if_not_exists_20261127('li_member_wallet', 'idx_member_wallet_member_id', '`member_id`')//
CALL add_index_if_not_exists_20261127('li_wallet_log', 'idx_wallet_log_member_create', '`member_id`, `create_time`')//
CALL add_index_if_not_exists_20261127('li_member_points_history', 'idx_points_history_member_create', '`member_id`, `create_time`')//

-- ==================== P1：高频交互 / 明细 / 客服 / 权限表（16 张表，24 个索引） ====================
CALL add_index_if_not_exists_20261127('li_member_address', 'idx_member_address_member_id', '`member_id`')//

CALL add_index_if_not_exists_20261127('li_member_evaluation', 'idx_evaluation_goods_status', '`goods_id`, `status`, `create_time`')//
CALL add_index_if_not_exists_20261127('li_member_evaluation', 'idx_evaluation_member_id', '`member_id`')//
CALL add_index_if_not_exists_20261127('li_member_evaluation', 'idx_evaluation_store_id', '`store_id`')//

CALL add_index_if_not_exists_20261127('li_goods_collection', 'idx_goods_collection_member_sku', '`member_id`, `sku_id`')//
CALL add_index_if_not_exists_20261127('li_store_collection', 'idx_store_collection_member_store', '`member_id`, `store_id`')//

CALL add_index_if_not_exists_20261127('li_foot_print', 'idx_foot_print_member_time', '`member_id`, `update_time`')//
CALL add_index_if_not_exists_20261127('li_foot_print', 'idx_foot_print_member_sku', '`member_id`, `sku_id`')//

CALL add_index_if_not_exists_20261127('li_order_log', 'idx_order_log_order_sn', '`order_sn`')//
CALL add_index_if_not_exists_20261127('li_order_package', 'idx_order_package_order_sn', '`order_sn`')//
CALL add_index_if_not_exists_20261127('li_order_package_item', 'idx_order_package_item_order_sn', '`order_sn`')//
CALL add_index_if_not_exists_20261127('li_order_package_item', 'idx_order_package_item_package_no', '`package_no`')//

CALL add_index_if_not_exists_20261127('li_im_message', 'idx_im_message_talk_create', '`talk_id`, `create_time`')//

CALL add_index_if_not_exists_20261127('li_receipt', 'idx_receipt_order_sn', '`order_sn`')//
CALL add_index_if_not_exists_20261127('li_receipt', 'idx_receipt_member_id', '`member_id`')//
CALL add_index_if_not_exists_20261127('li_receipt', 'idx_receipt_store_id', '`store_id`')//

CALL add_index_if_not_exists_20261127('li_refund_log', 'idx_refund_log_after_sale_no', '`after_sale_no`')//
CALL add_index_if_not_exists_20261127('li_refund_log', 'idx_refund_log_order_sn', '`order_sn`')//

CALL add_index_if_not_exists_20261127('li_bill', 'idx_bill_sn', '`sn`')//

CALL add_index_if_not_exists_20261127('li_member_message', 'idx_member_message_member_status', '`member_id`, `status`, `create_time`')//
CALL add_index_if_not_exists_20261127('li_member_notice', 'idx_member_notice_member_id', '`member_id`')//

CALL add_index_if_not_exists_20261127('li_clerk', 'idx_clerk_member_id', '`member_id`')//
CALL add_index_if_not_exists_20261127('li_clerk', 'idx_clerk_store_id', '`store_id`')//

CALL add_index_if_not_exists_20261127('li_user_role', 'idx_user_role_user_id', '`user_id`')//

-- ==================== P2：促销 / 资产 / 客服 / 店铺 / 权限补充（19 张表，25 个索引） ====================
CALL add_index_if_not_exists_20261127('li_promotion_goods', 'idx_promotion_goods_promotion_id', '`promotion_id`')//
CALL add_index_if_not_exists_20261127('li_promotion_goods', 'idx_promotion_goods_sku_id', '`sku_id`')//

CALL add_index_if_not_exists_20261127('li_recharge', 'idx_recharge_sn', '`recharge_sn`')//
CALL add_index_if_not_exists_20261127('li_recharge', 'idx_recharge_member_id', '`member_id`')//

CALL add_index_if_not_exists_20261127('li_member_withdraw_apply', 'idx_withdraw_apply_sn', '`sn`')//
CALL add_index_if_not_exists_20261127('li_member_withdraw_apply', 'idx_withdraw_apply_member_id', '`member_id`')//

CALL add_index_if_not_exists_20261127('li_im_talk', 'idx_im_talk_user1_user2', '`user_id1`, `user_id2`')//
CALL add_index_if_not_exists_20261127('li_im_talk', 'idx_im_talk_user2', '`user_id2`')//

CALL add_index_if_not_exists_20261127('li_store', 'idx_store_member_id', '`member_id`')//
CALL add_index_if_not_exists_20261127('li_store_detail', 'idx_store_detail_store_id', '`store_id`')//

CALL add_index_if_not_exists_20261127('li_distribution_goods', 'idx_dist_goods_sku_id', '`sku_id`')//
CALL add_index_if_not_exists_20261127('li_distribution_goods', 'idx_dist_goods_store_id', '`store_id`')//

CALL add_index_if_not_exists_20261127('li_seckill_apply', 'idx_seckill_apply_seckill_id', '`seckill_id`')//
CALL add_index_if_not_exists_20261127('li_seckill_apply', 'idx_seckill_apply_sku_id', '`sku_id`')//

CALL add_index_if_not_exists_20261127('li_freight_template_child', 'idx_freight_child_template_id', '`freight_template_id`')//
CALL add_index_if_not_exists_20261127('li_file', 'idx_file_owner_dir', '`owner_id`, `file_directory_id`')//

CALL add_index_if_not_exists_20261127('li_kanjia_activity', 'idx_kanjia_member_sku', '`member_id`, `sku_id`')//
CALL add_index_if_not_exists_20261127('li_kanjia_activity_log', 'idx_kanjia_log_activity_id', '`kanjia_activity_id`')//

CALL add_index_if_not_exists_20261127('li_member_coupon_sign', 'idx_coupon_sign_member_act', '`member_id`, `coupon_activity_Id`')//
CALL add_index_if_not_exists_20261127('li_order_complaint_communication', 'idx_complaint_comm_complain_id', '`complain_id`')//

CALL add_index_if_not_exists_20261127('li_role_menu', 'idx_role_menu_role_id', '`role_id`')//
CALL add_index_if_not_exists_20261127('li_store_menu_role', 'idx_store_menu_role_role_id', '`role_id`')//
CALL add_index_if_not_exists_20261127('li_clerk_role', 'idx_clerk_role_clerk_id', '`clerk_id`')//

CALL add_index_if_not_exists_20261127('li_s_platform_view_data', 'idx_platform_view_date_store', '`date`, `store_id`')//
CALL add_index_if_not_exists_20261127('li_store_message', 'idx_store_message_store_status', '`store_id`, `status`')//

DROP PROCEDURE IF EXISTS add_index_if_not_exists_20261127//

-- ==================== 清理左前缀完全被覆盖的 11 个历史冗余普通索引 ====================
DROP PROCEDURE IF EXISTS drop_redundant_index_20261127//
CREATE PROCEDURE drop_redundant_index_20261127(
    IN p_table VARCHAR(64),
    IN p_drop_index VARCHAR(64),
    IN p_cover_index VARCHAR(64)
)
BEGIN
    IF EXISTS (
        SELECT 1 FROM information_schema.STATISTICS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = p_table AND INDEX_NAME = p_drop_index
    ) AND EXISTS (
        SELECT 1 FROM information_schema.STATISTICS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = p_table AND INDEX_NAME = p_cover_index
    ) THEN
        SET @ddl = CONCAT('ALTER TABLE `', p_table, '` DROP INDEX `', p_drop_index, '`');
        PREPARE stmt FROM @ddl;
        EXECUTE stmt;
        DEALLOCATE PREPARE stmt;
    END IF;
END//

CALL drop_redundant_index_20261127('li_appointment_verification_code', 'idx_order_sn', 'idx_order_status')//
CALL drop_redundant_index_20261127('li_card_key', 'idx_order_sn', 'idx_order_status')//
CALL drop_redundant_index_20261127('li_category_parameter', 'idx_li_category_parameter_category_id', 'uk_li_category_parameter_category_parameter')//
CALL drop_redundant_index_20261127('li_distribution_bank_card', 'idx_dbc_distribution', 'idx_dbc_distribution_default')//
CALL drop_redundant_index_20261127('li_distribution_order', 'idx_do_performance_distributor', 'idx_do_perf_payment')//
CALL drop_redundant_index_20261127('li_goods_group_goods', 'idx_li_goods_group_goods_group_id', 'uk_li_goods_group_goods')//
CALL drop_redundant_index_20261127('li_live_user', 'idx_li_live_user_live_room_id', 'uk_li_live_user_room_user')//
CALL drop_redundant_index_20261127('li_member_experience_log', 'idx_li_member_experience_log_member_rule', 'uk_li_member_experience_log_member_rule_biz')//
CALL drop_redundant_index_20261127('li_member_group_user', 'idx_group_id', 'uniq_group_member')//
CALL drop_redundant_index_20261127('li_member_sign', 'query_member_id', 'uk_member_day')//
CALL drop_redundant_index_20261127('li_order_gift_card_record', 'idx_li_order_gift_card_record_order', 'idx_pickup_order_flow')//

DROP PROCEDURE IF EXISTS drop_redundant_index_20261127//

-- ==================== 金额列精度规范化（double -> decimal(18,2)，与 Java BigDecimal 对齐） ====================
DROP PROCEDURE IF EXISTS fix_double_money_cols_20261127//
CREATE PROCEDURE fix_double_money_cols_20261127()
BEGIN
    IF EXISTS (
        SELECT 1 FROM information_schema.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_distribution_order' AND COLUMN_NAME = 'invite_commission' AND DATA_TYPE = 'double'
    ) THEN
        ALTER TABLE `li_distribution_order`
            MODIFY COLUMN `invite_commission` decimal(18,2) DEFAULT NULL COMMENT '二级邀请佣金';
    END IF;
    IF EXISTS (
        SELECT 1 FROM information_schema.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_distribution_order' AND COLUMN_NAME = 'invite_sell_back_rebate' AND DATA_TYPE = 'double'
    ) THEN
        ALTER TABLE `li_distribution_order`
            MODIFY COLUMN `invite_sell_back_rebate` decimal(18,2) DEFAULT 0.00 COMMENT '二级邀请佣金退款冲回金额';
    END IF;
    IF EXISTS (
        SELECT 1 FROM information_schema.COLUMNS
        WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_member_share_buy_log' AND COLUMN_NAME = 'order_amount' AND DATA_TYPE = 'double'
    ) THEN
        ALTER TABLE `li_member_share_buy_log`
            MODIFY COLUMN `order_amount` decimal(18,2) DEFAULT NULL COMMENT '订单金额';
    END IF;
END//

CALL fix_double_money_cols_20261127()//
DROP PROCEDURE IF EXISTS fix_double_money_cols_20261127//
DELIMITER ;
