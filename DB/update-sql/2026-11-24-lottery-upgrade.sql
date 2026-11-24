-- 抽奖活动升级：免费或积分参与、商品领奖与订单结算、统一流水活动结算金额。
-- @author Bulbasaur
-- @since 2026-11-24
-- 依赖2026-11-14-lottery.sql、2026-11-15-lottery-menu.sql及已有li_timed_task、li_store_flow、li_bill等基础表。
-- 本文件替代同日三份拆分脚本，已执行过其中部分脚本的环境也可执行；只补缺失结构并保留已有配置。
-- 执行前备份并停止API和流水写入任务，在目标数据库连接中整份执行（需支持DELIMITER及存储过程）。
-- 不写死库名、不清空业务表、不修改角色菜单授权；旧活动默认免费，旧记录费用为0。
-- 已有领奖记录没有中奖售价时不按当前价猜测回填，需要核对原始依据。
-- 流水迁移在发现多个非零旧金额、非法精度或新旧值冲突时终止，不覆盖已有金额。
-- 核对迁移成功后删除流水表三个旧金额列；bill_price和历史账单金额不变。
-- 重复执行不会重建已退役的流水列，也不覆盖任务的Cron和启停状态。
-- DDL会隐式提交，整份脚本不能作为一个事务整体回滚；失败时新增结构可能保留，修正冲突后可重试。
-- 升级完成后启动配套新版本API，重新编译管理端、商家端和移动端。

-- 一、抽奖参与方式、商品奖池及领奖消息
SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_activity' AND COLUMN_NAME='participation_mode')=0, 'ALTER TABLE li_lottery_activity ADD COLUMN participation_mode varchar(16) NOT NULL DEFAULT ''FREE'' COMMENT ''FREE免费 POINTS积分''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_activity' AND COLUMN_NAME='cost_points')=0, 'ALTER TABLE li_lottery_activity ADD COLUMN cost_points bigint NOT NULL DEFAULT 0 COMMENT ''每次积分抽奖消耗的整数积分，免费为0''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_prize' AND COLUMN_NAME='sku_id')=0, 'ALTER TABLE li_lottery_prize ADD COLUMN sku_id varchar(64) DEFAULT NULL COMMENT ''li_goods_sku.id，仅GOODS填写''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_prize' AND COLUMN_NAME='goods_name')=0, 'ALTER TABLE li_lottery_prize ADD COLUMN goods_name varchar(255) DEFAULT NULL COMMENT ''配置时商品名称快照''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_prize' AND COLUMN_NAME='goods_specs')=0, 'ALTER TABLE li_lottery_prize ADD COLUMN goods_specs varchar(1000) DEFAULT NULL COMMENT ''配置时规格快照''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_prize' AND COLUMN_NAME='goods_image')=0, 'ALTER TABLE li_lottery_prize ADD COLUMN goods_image varchar(1000) DEFAULT NULL COMMENT ''配置时缩略图快照''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_record' AND COLUMN_NAME='consumed_points')=0, 'ALTER TABLE li_lottery_record ADD COLUMN consumed_points bigint NOT NULL DEFAULT 0 COMMENT ''实际消耗整数积分，免费为0''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_member_message' AND COLUMN_NAME='business_type')=0, 'ALTER TABLE li_member_message ADD COLUMN business_type varchar(32) DEFAULT NULL COMMENT ''业务跳转类型，LOTTERY_CLAIM领奖 GOODS_ARRIVAL到货''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

SET @lottery_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_member_message' AND COLUMN_NAME='business_id')=0, 'ALTER TABLE li_member_message ADD COLUMN business_id varchar(64) DEFAULT NULL COMMENT ''业务记录ID，领奖为li_lottery_claim.id''', 'SELECT 1');
PREPARE lottery_statement FROM @lottery_ddl;
EXECUTE lottery_statement;
DEALLOCATE PREPARE lottery_statement;

CREATE TABLE IF NOT EXISTS li_lottery_claim (
 id varchar(64) NOT NULL COMMENT '与li_lottery_record.id一致',
 create_by varchar(64) DEFAULT NULL, create_time datetime(3) DEFAULT NULL,
 update_by varchar(64) DEFAULT NULL, update_time datetime(3) DEFAULT NULL, delete_flag bit(1) NOT NULL DEFAULT b'0',
 member_id varchar(64) NOT NULL COMMENT '中奖li_member.id', activity_name varchar(100) NOT NULL, prize_name varchar(100) NOT NULL,
 goods_id varchar(64) NOT NULL, sku_id varchar(64) NOT NULL, store_id varchar(64) NOT NULL,
 store_name varchar(255) DEFAULT NULL COMMENT '中奖时店铺名称快照',
 member_name varchar(64) DEFAULT NULL COMMENT '中奖时会员名称快照',
 settlement_price decimal(18,2) DEFAULT NULL COMMENT '中奖时SKU售价快照，元，确认收货后平台按此价全额结算',
 settlement_flow_id varchar(64) DEFAULT NULL COMMENT '确认收货生成的li_store_flow.id，未入账为空',
 goods_name varchar(255) DEFAULT NULL, goods_specs varchar(1000) DEFAULT NULL, goods_image varchar(1000) DEFAULT NULL,
 status varchar(32) NOT NULL COMMENT 'PENDING_ADDRESS PENDING_SHIPMENT SHIPPED COMPLETED EXPIRED',
 deadline datetime(3) NOT NULL COMMENT '中奖后14乘24小时，Asia/Shanghai，不含此时刻；仅限制填地址',
 notice_sent bit(1) NOT NULL DEFAULT b'0', receiver_name varchar(64) DEFAULT NULL, receiver_mobile varchar(20) DEFAULT NULL,
 address_path varchar(255) DEFAULT NULL, address_id_path varchar(255) DEFAULT NULL, address_detail varchar(512) DEFAULT NULL,
 address_id varchar(64) DEFAULT NULL, claimed_at datetime(3) DEFAULT NULL,
 logistics_id varchar(64) DEFAULT NULL, logistics_name varchar(255) DEFAULT NULL, logistics_code varchar(64) DEFAULT NULL,
 logistics_no varchar(64) DEFAULT NULL, shipped_at datetime(3) DEFAULT NULL, received_at datetime(3) DEFAULT NULL,
 PRIMARY KEY(id), KEY idx_lottery_claim_member(member_id,create_time), KEY idx_lottery_claim_expire(status,deadline),
 KEY idx_lottery_claim_notice(status,notice_sent,create_time)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COMMENT='抽奖商品领奖、订单关联及发货状态';

-- 当前系统按li_timed_task独立调度，不能仅实现EveryMinuteExecute而不注册任务。
-- 已有同ID或同执行体任务时保留其Cron及启停设置。
INSERT INTO li_timed_task (id,task_name,group_name,bean_name,method_name,cron,status,description)
SELECT 'LotteryClaimMinuteExecute','抽奖商品领奖维护','营销任务','lotteryClaimMinuteExecute','execute','0 * * * * ?',1,
 '每分钟归还14天未填地址的商品库存，重试待领奖站内信；不退抽奖积分和次数'
WHERE NOT EXISTS (
 SELECT 1 FROM li_timed_task WHERE id='LotteryClaimMinuteExecute'
 OR (bean_name IN ('lotteryClaimMinuteExecute','LotteryClaimMinuteExecute') AND method_name='execute')
);

-- 二、领奖售价与店铺快照（兼顾已有领奖表），账单抽奖分类金额
SET @lottery_settlement_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_claim' AND COLUMN_NAME='store_name')=0, 'ALTER TABLE li_lottery_claim ADD COLUMN store_name varchar(255) DEFAULT NULL COMMENT ''中奖时店铺名称快照''', 'SELECT 1');
PREPARE lottery_settlement_statement FROM @lottery_settlement_ddl;
EXECUTE lottery_settlement_statement;
DEALLOCATE PREPARE lottery_settlement_statement;

SET @lottery_settlement_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_claim' AND COLUMN_NAME='member_name')=0, 'ALTER TABLE li_lottery_claim ADD COLUMN member_name varchar(64) DEFAULT NULL COMMENT ''中奖时会员名称快照''', 'SELECT 1');
PREPARE lottery_settlement_statement FROM @lottery_settlement_ddl;
EXECUTE lottery_settlement_statement;
DEALLOCATE PREPARE lottery_settlement_statement;

SET @lottery_settlement_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_claim' AND COLUMN_NAME='settlement_price')=0, 'ALTER TABLE li_lottery_claim ADD COLUMN settlement_price decimal(18,2) DEFAULT NULL COMMENT ''中奖时SKU售价快照，元，确认收货后平台按此价全额结算''', 'SELECT 1');
PREPARE lottery_settlement_statement FROM @lottery_settlement_ddl;
EXECUTE lottery_settlement_statement;
DEALLOCATE PREPARE lottery_settlement_statement;

SET @lottery_settlement_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_lottery_claim' AND COLUMN_NAME='settlement_flow_id')=0, 'ALTER TABLE li_lottery_claim ADD COLUMN settlement_flow_id varchar(64) DEFAULT NULL COMMENT ''确认收货生成的li_store_flow.id，未入账为空''', 'SELECT 1');
PREPARE lottery_settlement_statement FROM @lottery_settlement_ddl;
EXECUTE lottery_settlement_statement;
DEALLOCATE PREPARE lottery_settlement_statement;

SET @lottery_settlement_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_bill' AND COLUMN_NAME='lottery_settlement_price')=0, 'ALTER TABLE li_bill ADD COLUMN lottery_settlement_price decimal(18,2) NOT NULL DEFAULT 0 COMMENT ''账期内抽奖商品结算，元，已包含于bill_price''', 'SELECT 1');
PREPARE lottery_settlement_statement FROM @lottery_settlement_ddl;
EXECUTE lottery_settlement_statement;
DEALLOCATE PREPARE lottery_settlement_statement;


-- 三、迁移并合并流水活动结算字段，保留积分、砍价、抽奖的独立分类
DELIMITER $$
DROP PROCEDURE IF EXISTS migrate_store_flow_activity_settlement_20261124$$
CREATE PROCEDURE migrate_store_flow_activity_settlement_20261124()
BEGIN
    DECLARE has_points INT DEFAULT 0;
    DECLARE has_kanjia INT DEFAULT 0;
    DECLARE has_lottery INT DEFAULT 0;
    DECLARE EXIT HANDLER FOR SQLEXCEPTION
    BEGIN
        ROLLBACK;
        RESIGNAL;
    END;

    IF NOT EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema=DATABASE()
                   AND table_name='li_store_flow' AND column_name='activity_settlement_type') THEN
        ALTER TABLE li_store_flow ADD COLUMN activity_settlement_type varchar(16) NOT NULL DEFAULT 'NONE'
            COMMENT '结算来源：NONE无活动、POINTS积分商品、KANJIA砍价商品、LOTTERY抽奖商品，退款沿用原付款类型';
    END IF;
    IF NOT EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema=DATABASE()
                   AND table_name='li_store_flow' AND column_name='activity_settlement_price') THEN
        ALTER TABLE li_store_flow ADD COLUMN activity_settlement_price decimal(18,2) NOT NULL DEFAULT 0
            COMMENT '活动商品结算金额，元，退款为本次冲回额；已包含在bill_price中，不重复相加';
    END IF;

    SELECT COUNT(*) INTO has_points FROM information_schema.columns WHERE table_schema=DATABASE()
        AND table_name='li_store_flow' AND column_name='point_settlement_price';
    SELECT COUNT(*) INTO has_kanjia FROM information_schema.columns WHERE table_schema=DATABASE()
        AND table_name='li_store_flow' AND column_name='kanjia_settlement_price';
    SELECT COUNT(*) INTO has_lottery FROM information_schema.columns WHERE table_schema=DATABASE()
        AND table_name='li_store_flow' AND column_name='lottery_settlement_price';

    -- 动态表达式支持尚未添加抽奖旧列的数据库，以及删除旧列后的重复执行。
    SET @activity_points_expr = IF(has_points=1, 'COALESCE(sf.point_settlement_price,0)', '0');
    SET @activity_kanjia_expr = IF(has_kanjia=1, 'COALESCE(sf.kanjia_settlement_price,0)', '0');
    SET @activity_lottery_expr = IF(has_lottery=1, 'COALESCE(sf.lottery_settlement_price,0)', '0');
    SET @activity_count_expr = CONCAT('((', @activity_points_expr, '<>0)+(', @activity_kanjia_expr,
        '<>0)+(', @activity_lottery_expr, '<>0))');
    SET @activity_price_expr = CONCAT('(', @activity_points_expr, '+', @activity_kanjia_expr, '+', @activity_lottery_expr, ')');
    SET @activity_type_expr = CONCAT('CASE WHEN ', @activity_points_expr, '<>0 THEN ''POINTS'' WHEN ',
        @activity_kanjia_expr, '<>0 THEN ''KANJIA'' WHEN ', @activity_lottery_expr,
        '<>0 THEN ''LOTTERY'' ELSE ''NONE'' END');
    SET @activity_invalid_expr = CONCAT(@activity_count_expr, '>1 OR ', @activity_points_expr,
        '<0 OR ', @activity_kanjia_expr, '<0 OR ', @activity_lottery_expr, '<0 OR ',
        @activity_price_expr, '>=10000000000000000 OR ABS(', @activity_price_expr,
        '-ROUND(', @activity_price_expr, ',2))>0.0000001 OR ',
        'sf.activity_settlement_type IS NULL OR sf.activity_settlement_price IS NULL OR ',
        'sf.activity_settlement_type NOT IN (''NONE'',''POINTS'',''KANJIA'',''LOTTERY'') OR ',
        'sf.activity_settlement_price<0 OR (sf.activity_settlement_type=''NONE'' AND sf.activity_settlement_price<>0) OR (',
        @activity_count_expr, '=1 AND (sf.activity_settlement_type<>''NONE'' OR sf.activity_settlement_price<>0) AND (',
        'sf.activity_settlement_type<>(', @activity_type_expr, ') OR sf.activity_settlement_price<>ROUND(', @activity_price_expr, ',2)))');

    START TRANSACTION;
    SET @activity_settlement_sql = CONCAT('SELECT COUNT(*) INTO @activity_invalid_count FROM li_store_flow sf WHERE ', @activity_invalid_expr);
    PREPARE activity_settlement_statement FROM @activity_settlement_sql;
    EXECUTE activity_settlement_statement;
    DEALLOCATE PREPARE activity_settlement_statement;
    IF @activity_invalid_count>0 THEN
        SET @activity_settlement_sql = CONCAT('SELECT sf.id,sf.flow_type,sf.order_sn FROM li_store_flow sf WHERE ', @activity_invalid_expr, ' LIMIT 50');
        PREPARE activity_settlement_statement FROM @activity_settlement_sql;
        EXECUTE activity_settlement_statement;
        DEALLOCATE PREPARE activity_settlement_statement;
        SIGNAL SQLSTATE '45000' SET MESSAGE_TEXT='Activity settlement conflict: inspect listed flow IDs; no amounts migrated or legacy columns removed';
    END IF;

    IF has_points+has_kanjia+has_lottery>0 THEN
        SET @activity_settlement_sql = CONCAT('UPDATE li_store_flow sf SET sf.activity_settlement_type=(', @activity_type_expr,
            '),sf.activity_settlement_price=ROUND(', @activity_price_expr, ',2) WHERE ', @activity_count_expr,
            '=1 AND sf.activity_settlement_type=''NONE'' AND sf.activity_settlement_price=0');
        PREPARE activity_settlement_statement FROM @activity_settlement_sql;
        EXECUTE activity_settlement_statement;
        DEALLOCATE PREPARE activity_settlement_statement;

        -- 零金额不按组合促销标签猜类型，优先取订单主类型，再取明确的单一流水类型。
        SET @activity_settlement_sql = CONCAT('UPDATE li_store_flow sf LEFT JOIN li_order o ON o.sn=sf.order_sn ',
            'SET sf.activity_settlement_type=CASE WHEN o.order_promotion_type IN (''POINTS'',''KANJIA'',''LOTTERY'') ',
            'THEN o.order_promotion_type WHEN sf.order_promotion_type IN (''POINTS'',''KANJIA'',''LOTTERY'') ',
            'THEN sf.order_promotion_type ELSE ''NONE'' END WHERE ', @activity_count_expr,
            '=0 AND sf.activity_settlement_type=''NONE'' AND sf.activity_settlement_price=0');
        PREPARE activity_settlement_statement FROM @activity_settlement_sql;
        EXECUTE activity_settlement_statement;
        DEALLOCATE PREPARE activity_settlement_statement;

        SET @activity_settlement_sql = CONCAT('SELECT COUNT(*) INTO @activity_mismatch_count FROM li_store_flow sf WHERE ',
            @activity_count_expr, '=1 AND (sf.activity_settlement_type<>(', @activity_type_expr,
            ') OR sf.activity_settlement_price<>ROUND(', @activity_price_expr, ',2))');
        PREPARE activity_settlement_statement FROM @activity_settlement_sql;
        EXECUTE activity_settlement_statement;
        DEALLOCATE PREPARE activity_settlement_statement;
        IF @activity_mismatch_count>0 THEN
            SIGNAL SQLSTATE '45000' SET MESSAGE_TEXT='Activity settlement verification failed; transaction rolled back and legacy columns preserved';
        END IF;
    END IF;
    COMMIT;

    -- 仅在迁移、核对全部成功后退役旧列；DDL不能随上面的DML事务整体回滚。
    IF has_points=1 THEN ALTER TABLE li_store_flow DROP COLUMN point_settlement_price; END IF;
    IF has_kanjia=1 THEN ALTER TABLE li_store_flow DROP COLUMN kanjia_settlement_price; END IF;
    IF has_lottery=1 THEN ALTER TABLE li_store_flow DROP COLUMN lottery_settlement_price; END IF;
END$$
CALL migrate_store_flow_activity_settlement_20261124()$$
DROP PROCEDURE IF EXISTS migrate_store_flow_activity_settlement_20261124$$
DELIMITER ;

-- 验收：按付款/退款和活动分类核对迁移前后金额，商家应结与历史账单总额必须保持不变。
SELECT flow_type,activity_settlement_type,COUNT(*) AS flow_count,
       SUM(activity_settlement_price) AS activity_settlement_total,SUM(bill_price) AS merchant_bill_total
FROM li_store_flow GROUP BY flow_type,activity_settlement_type;
