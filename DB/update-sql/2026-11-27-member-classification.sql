-- 客户分组、标签、规则分群与统一运营一期升级。仅提供脚本，不自动执行。
-- @author Bulbasaur
-- @since 2026-11-27
-- MySQL 8，选择目标业务库后人工执行，不写死库名、不新增USE。
-- DDL会隐式提交，不承诺整份脚本事务回滚。不会清空、去重或覆盖历史客户关系。
-- 若预检查发现重复关系则中止，请先备份并人工核对，不能自动删除历史关联。
-- 新增表IF NOT EXISTS仅支持同版本重跑；已有同名异构表须先核对结构。

DELIMITER //
DROP PROCEDURE IF EXISTS member_classification_preflight//
CREATE PROCEDURE member_classification_preflight()
BEGIN
 IF EXISTS (SELECT 1 FROM li_member_group_user GROUP BY group_id,member_id HAVING COUNT(*)>1) THEN
  SIGNAL SQLSTATE '45000' SET MESSAGE_TEXT='Duplicate member group relations: review historical rows before upgrade';
 END IF;
END//
CALL member_classification_preflight()//
DROP PROCEDURE member_classification_preflight//
DELIMITER ;

CREATE TABLE IF NOT EXISTS li_member_tag_category (
 id varchar(64) NOT NULL PRIMARY KEY, name varchar(50) NOT NULL,
 category_id varchar(64) NOT NULL DEFAULT '0', enabled tinyint(1) NOT NULL DEFAULT 1,
 delete_flag tinyint(1) NOT NULL DEFAULT 0, created_by varchar(64) NOT NULL,
 active_name varchar(128) GENERATED ALWAYS AS (IF(delete_flag=0,CONCAT('NAME:',name),CONCAT('DELETED:',id))) STORED,
 UNIQUE KEY uk_tag_category_name (active_name),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_tag (
 id varchar(64) NOT NULL PRIMARY KEY, name varchar(50) NOT NULL,
 category_id varchar(64) NOT NULL, enabled tinyint(1) NOT NULL DEFAULT 1,
 delete_flag tinyint(1) NOT NULL DEFAULT 0, created_by varchar(64) NOT NULL,
 active_name varchar(128) GENERATED ALWAYS AS (IF(delete_flag=0,CONCAT('NAME:',name),CONCAT('DELETED:',id))) STORED,
 UNIQUE KEY uk_tag_name (category_id,active_name), KEY idx_tag_category (category_id),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_tag_relation (
 tag_id varchar(64) NOT NULL, member_id varchar(64) NOT NULL,
 delete_flag tinyint(1) NOT NULL DEFAULT 0, created_by varchar(64) NOT NULL,
 PRIMARY KEY(tag_id,member_id), KEY idx_tag_member(member_id,delete_flag),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_metric_batch (
 id varchar(64) NOT NULL PRIMARY KEY,
 status varchar(16) NOT NULL COMMENT 'PENDING待计算/RUNNING计算中/SUCCESS成功/FAILED失败',
 payment_cutoff datetime NOT NULL COMMENT '支付统计右开边界，上海零点；退款按采集时成功状态',
 complete_time datetime NULL, error_message varchar(300) NULL,
 KEY idx_metric_batch_state(status,create_time),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_metric (
 batch_id varchar(64) NOT NULL, member_id varchar(64) NOT NULL,
 period_days int NOT NULL COMMENT '0累计/30/90/365天', purchase_count bigint NOT NULL,
 net_amount decimal(18,2) NOT NULL COMMENT '净成交金额元，含运费和购物卡，不含补贴',
 last_purchase_time datetime NULL, PRIMARY KEY(batch_id,period_days,member_id),
 KEY idx_metric_count(batch_id,period_days,purchase_count), KEY idx_metric_amount(batch_id,period_days,net_amount),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_segment (
 id varchar(64) NOT NULL PRIMARY KEY, name varchar(50) NOT NULL,
 rule_json json NOT NULL COMMENT '白名单规则快照，相对日期在每次计算解析',
 rule_version bigint NOT NULL DEFAULT 1, snapshot_id varchar(64) NULL,
 enabled tinyint(1) NOT NULL DEFAULT 1, delete_flag tinyint(1) NOT NULL DEFAULT 0,
 dependency_error varchar(300) NULL, created_by varchar(64) NOT NULL,
 active_name varchar(128) GENERATED ALWAYS AS (IF(delete_flag=0,CONCAT('NAME:',name),CONCAT('DELETED:',id))) STORED,
 UNIQUE KEY uk_segment_name(active_name),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_audience_snapshot (
 id varchar(64) NOT NULL PRIMARY KEY, source_json json NOT NULL,
 segment_id varchar(64) NULL, rule_version bigint NULL, batch_id varchar(64) NULL,
 status varchar(16) NOT NULL COMMENT 'PENDING待算/RUNNING计算中/SUCCESS已发布/FAILED可重试',
 member_count bigint NOT NULL DEFAULT 0, complete_time datetime NULL,
 error_message varchar(300) NULL, created_by varchar(64) NOT NULL,
 KEY idx_audience_state(status,id), KEY idx_audience_segment(segment_id,rule_version,status),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_audience_member (
 snapshot_id varchar(64) NOT NULL, member_id varchar(64) NOT NULL,
 PRIMARY KEY(snapshot_id,member_id), KEY idx_audience_member(member_id,snapshot_id),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_operation_task (
 id varchar(64) NOT NULL PRIMARY KEY, snapshot_id varchar(64) NOT NULL,
 action varchar(32) NOT NULL COMMENT 'GROUP_ADD/GROUP_REMOVE/TAG_ADD/TAG_REMOVE/COUPON',
 target_ids json NOT NULL, coupon_snapshot json NULL COMMENT '创建任务时券配置快照，修改配置后旧任务拒绝发放', request_key varchar(64) NOT NULL, request_json json NOT NULL,
 created_by varchar(64) NOT NULL, status varchar(16) NOT NULL COMMENT 'PENDING待执行/RUNNING执行中/SUCCESS完成/PARTIAL部分失败/FAILED失败',
 complete_time datetime NULL, UNIQUE KEY uk_operation_request(created_by,request_key),
 KEY idx_operation_state(status,id), KEY idx_operation_snapshot(snapshot_id),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

CREATE TABLE IF NOT EXISTS li_member_operation_detail (
 task_id varchar(64) NOT NULL, member_id varchar(64) NOT NULL,
 status varchar(16) NOT NULL COMMENT 'PENDING待处理/SUCCESS成功/FAILED失败/SKIPPED失效客户',
 member_coupon_id varchar(64) NULL COMMENT '成功发放的li_member_coupon主键', attempts int NOT NULL DEFAULT 0, error_message varchar(300) NULL,
 complete_time datetime NULL, PRIMARY KEY(task_id,member_id), KEY idx_operation_detail(task_id,status,member_id),
 create_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3),
 update_time datetime(3) NOT NULL DEFAULT CURRENT_TIMESTAMP(3) ON UPDATE CURRENT_TIMESTAMP(3)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- 复用历史关联；移除后恢复原行，唯一键不包含逻辑删除位。
SET @classification_ddl=IF(NOT EXISTS(SELECT 1 FROM information_schema.STATISTICS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_member_group_user' AND INDEX_NAME='uk_member_group_pair'),
 'ALTER TABLE li_member_group_user ADD UNIQUE KEY uk_member_group_pair(group_id,member_id)', 'SELECT 1');
PREPARE classification_stmt FROM @classification_ddl;
EXECUTE classification_stmt;
DEALLOCATE PREPARE classification_stmt;

-- 当前领取记录按券和客户定位，减少限领校验的锁定范围。
SET @classification_ddl=IF(NOT EXISTS(SELECT 1 FROM information_schema.STATISTICS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_member_coupon' AND INDEX_NAME='idx_classification_coupon_member'),
 'ALTER TABLE li_member_coupon ADD INDEX idx_classification_coupon_member(coupon_id,member_id,delete_flag)', 'SELECT 1');
PREPARE classification_stmt FROM @classification_ddl;
EXECUTE classification_stmt;
DEALLOCATE PREPARE classification_stmt;

-- 两个独立调度配置，保留已有配置，不覆盖用户自行设定的Cron及启停状态。
INSERT INTO li_timed_task(id,task_name,group_name,bean_name,method_name,cron,status,description,create_time,update_time)
SELECT 'member-classification-worker','客户分类运营任务','客户运营','memberClassificationExecute','execute','0 * * * * ?',1,'消费名单、指标及逐客户运营任务',NOW(),NOW()
WHERE NOT EXISTS(SELECT 1 FROM li_timed_task WHERE id='member-classification-worker' OR (bean_name='memberClassificationExecute' AND method_name='execute'));
INSERT INTO li_timed_task(id,task_name,group_name,bean_name,method_name,cron,status,description,create_time,update_time)
SELECT 'member-classification-daily','每日客户分群刷新','客户运营','memberClassificationExecute','daily','0 10 0 * * ?',1,'上海业务日交易指标及规则分群每日刷新',NOW(),NOW()
WHERE NOT EXISTS(SELECT 1 FROM li_timed_task WHERE id='member-classification-daily' OR (bean_name='memberClassificationExecute' AND method_name='daily'));

-- 统一菜单命名：将原「会员分组」调整为「客户分组」（已调整过则幂等跳过）。
UPDATE li_menu SET title='客户分组', update_by='Bulbasaur', update_time=NOW()
WHERE delete_flag=0 AND (name IN ('member-group','memberGroup') OR front_route IN ('member/group/index','member/group/index.vue')) AND title='会员分组';

-- 普通角色需人工分别分配查询/管理权限；不写li_role_menu。
INSERT INTO li_menu(id,create_by,create_time,delete_flag,update_by,update_time,front_route,level,name,parent_id,path,sort_order,title,permission)
SELECT UUID_SHORT(),'Bulbasaur',NOW(),0,'Bulbasaur',NOW(),'member/classification/TagManage',source.level,'member-tags',source.parent_id,'member-tags',COALESCE(source.sort_order,0)+0.1,'客户标签','/manager/member/classification/read*,/manager/member/classification/maintain/taxonomy*'
FROM li_menu source WHERE source.delete_flag=0 AND (source.front_route IN ('member/group/index','member/group/index.vue') OR source.name IN ('member-group','memberGroup') OR source.title IN ('客户分组','会员分组'))
 AND NOT EXISTS(SELECT 1 FROM li_menu WHERE name='member-tags' OR (front_route='member/classification/TagManage' AND title='客户标签')) ORDER BY source.id LIMIT 1;

-- 普通角色需人工分别分配查询/管理权限；不写li_role_menu。
INSERT INTO li_menu(id,create_by,create_time,delete_flag,update_by,update_time,front_route,level,name,parent_id,path,sort_order,title,permission)
SELECT UUID_SHORT(),'Bulbasaur',NOW(),0,'Bulbasaur',NOW(),'member/classification/SegmentManage',source.level,'member-segments',source.parent_id,'member-segments',COALESCE(source.sort_order,0)+0.2,'客户分群','/manager/member/classification/read*,/manager/member/classification/maintain/segments*,/manager/member/classification/compute*'
FROM li_menu source WHERE source.delete_flag=0 AND (source.front_route IN ('member/group/index','member/group/index.vue') OR source.name IN ('member-group','memberGroup') OR source.title IN ('客户分组','会员分组'))
 AND NOT EXISTS(SELECT 1 FROM li_menu WHERE name='member-segments' OR (front_route='member/classification/SegmentManage' AND title='客户分群')) ORDER BY source.id LIMIT 1;

-- 批量运营与名单发券挂载为「客户列表」下的按钮级权限节点（level=3），不在左侧主导航单独占菜单；不写li_role_menu。
INSERT INTO li_menu(id,create_by,create_time,delete_flag,update_by,update_time,front_route,level,name,parent_id,path,sort_order,title,permission)
SELECT UUID_SHORT(),'Bulbasaur',NOW(),0,'Bulbasaur',NOW(),'member/classification/OperationManage',3,'member-operations',source.id,'member-operations',0.1,'客户运营','/manager/member/classification/read*,/manager/member/classification/compute/snapshots*,/manager/member/classification/maintain/tasks*'
FROM li_menu source WHERE source.delete_flag=0 AND (source.name='memberList' OR source.front_route IN ('member/list/index','member/list/index.vue'))
 AND NOT EXISTS(SELECT 1 FROM li_menu WHERE name='member-operations' AND delete_flag=0) ORDER BY source.id LIMIT 1;

INSERT INTO li_menu(id,create_by,create_time,delete_flag,update_by,update_time,front_route,level,name,parent_id,path,sort_order,title,permission)
SELECT UUID_SHORT(),'Bulbasaur',NOW(),0,'Bulbasaur',NOW(),'member/classification/OperationManage',3,'member-classification-grant',source.id,'member-classification-grant',0.2,'客户名单发券','/manager/member/classification/grant*'
FROM li_menu source WHERE source.delete_flag=0 AND (source.name='memberList' OR source.front_route IN ('member/list/index','member/list/index.vue'))
 AND NOT EXISTS(SELECT 1 FROM li_menu WHERE name='member-classification-grant' AND delete_flag=0) ORDER BY source.id LIMIT 1;

-- 人工验证：菜单缺失时核对原客户分组菜单，不自动补建父菜单和角色授权。
SELECT name,title,permission FROM li_menu WHERE name IN ('member-tags','member-segments','member-operations','member-classification-grant');
SELECT id,bean_name,method_name,cron,status FROM li_timed_task WHERE bean_name='memberClassificationExecute';
-- 发布后重启manager-api并重新登录；首次在客户分群页面请求指标计算。
-- 后续需验收事务回滚、重启恢复、多实例防重和大数据量执行计划。
