-- SKU缺货登记与到货提醒统一初始化；作者 Bulbasaur；创建日期 2026-11-23。
-- 在已有商城基础库初始化本功能；需先具备会员/商户消息、消息渠道、菜单及li_timed_task基础表。
-- 本脚本包含：三张业务表、会员消息跳转字段、两类站内信模板、调度及两端菜单。
-- 直接使用最终结构和文案，不包含旧版本数据迁移、模板修补或历史消息修改。
-- 重复执行仅补缺失项，不覆盖已有模板、任务配置和菜单，不删除业务数据、不写角色关联表。
-- 模板及菜单使用数字ID，业务场景通过scene_code识别；任务表主键按现有varchar定义保留任务标识。
-- 不写死库名、不增加USE，请先在客户端选择目标数据库。
-- DDL可能隐式提交；后面的事务仅覆盖初始化配置DML，整份脚本不能作为一个事务整体回滚。

-- 一、登记轮次、主动补货事件、补货幂等凭据及会员消息跳转字段。
CREATE TABLE IF NOT EXISTS li_goods_arrival_registration (
 id varchar(64) NOT NULL,
 registration_sequence bigint NOT NULL AUTO_INCREMENT COMMENT '数据库递增登记序号，补货快照上限以界定登记范围',
 create_by varchar(64) DEFAULT NULL, create_time datetime(3) DEFAULT NULL,
 update_by varchar(64) DEFAULT NULL, update_time datetime(3) DEFAULT NULL, delete_flag bit(1) NOT NULL DEFAULT b'0',
 member_id varchar(64) NOT NULL COMMENT 'li_member.id', goods_id varchar(64) NOT NULL COMMENT 'li_goods.id',
 sku_id varchar(64) NOT NULL COMMENT 'li_goods_sku.id，一轮针对一个具体规格',
 status varchar(32) NOT NULL COMMENT 'WAITING PROCESSING NOTIFIED CANCELLED INVALID',
 active_slot tinyint DEFAULT 1 COMMENT '有效登记1，终止或站内信成功NULL，允许保留历史轮次',
 event_id varchar(64) DEFAULT NULL COMMENT 'li_goods_arrival_event.id，阻止旧事件重复激活',
 expires_at datetime(3) DEFAULT NULL COMMENT '补货起24小时，Asia/Shanghai，右端不包含',
 notice_status varchar(32) NOT NULL DEFAULT 'PENDING', notice_attempts int NOT NULL DEFAULT 0,
 notice_next_at datetime(3) DEFAULT NULL, notice_error varchar(500) DEFAULT NULL,
 PRIMARY KEY(id), UNIQUE KEY uk_arrival_sequence(registration_sequence), UNIQUE KEY uk_arrival_active(member_id,sku_id,active_slot),
 KEY idx_arrival_sequence(sku_id,registration_sequence),
 KEY idx_arrival_expand(sku_id,status,create_time), KEY idx_arrival_notice(status,notice_status,notice_next_at),
 KEY idx_arrival_expire(status,expires_at)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COMMENT='SKU缺货登记及每轮通知渠道状态';

CREATE TABLE IF NOT EXISTS li_goods_arrival_event (
 id varchar(64) NOT NULL,
 create_by varchar(64) DEFAULT NULL, create_time datetime(3) DEFAULT NULL,
 update_by varchar(64) DEFAULT NULL, update_time datetime(3) DEFAULT NULL, delete_flag bit(1) NOT NULL DEFAULT b'0',
 sku_id varchar(64) NOT NULL COMMENT '主动补货SKU，li_goods_sku.id',
 registration_cutoff bigint NOT NULL DEFAULT 0 COMMENT '补货持SKU锁时已提交登记的最大序号',
 occurred_at datetime(3) NOT NULL COMMENT '补货时刻，Asia/Shanghai', processed bit(1) NOT NULL DEFAULT b'0',
 PRIMARY KEY(id), KEY idx_arrival_event_pending(processed,occurred_at)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COMMENT='与主动补货同事务提交的持久到货事件';

CREATE TABLE IF NOT EXISTS li_goods_arrival_restock (
 id varchar(64) NOT NULL COMMENT '客户端补货请求ID，网络重试复用',
 create_by varchar(64) DEFAULT NULL, create_time datetime(3) DEFAULT NULL,
 update_by varchar(64) DEFAULT NULL, update_time datetime(3) DEFAULT NULL, delete_flag bit(1) NOT NULL DEFAULT b'0',
 sku_id varchar(64) NOT NULL COMMENT 'li_goods_sku.id', quantity int NOT NULL COMMENT '增加的正整数数量',
 operator varchar(255) DEFAULT NULL COMMENT '服务端当前操作人', PRIMARY KEY(id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COMMENT='后台主动补货幂等操作凭据，与库存同事务提交';

SET @arrival_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_member_message' AND COLUMN_NAME='business_type')=0,
 'ALTER TABLE li_member_message ADD COLUMN business_type varchar(32) DEFAULT NULL COMMENT ''业务跳转类型，GOODS_ARRIVAL到货提醒''', 'SELECT 1');
PREPARE arrival_stmt FROM @arrival_ddl;
EXECUTE arrival_stmt;
DEALLOCATE PREPARE arrival_stmt;
SET @arrival_ddl = IF((SELECT COUNT(*) FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA=DATABASE() AND TABLE_NAME='li_member_message' AND COLUMN_NAME='business_id')=0,
 'ALTER TABLE li_member_message ADD COLUMN business_id varchar(64) DEFAULT NULL COMMENT ''业务记录ID，到货提醒为SKU ID''', 'SELECT 1');
PREPARE arrival_stmt FROM @arrival_ddl;
EXECUTE arrival_stmt;
DEALLOCATE PREPARE arrival_stmt;


-- 二、会员到货提醒和商户缺货登记站内信模板，默认开启；本功能不接入外部通知渠道。
START TRANSACTION;

INSERT INTO li_notice_message (id,create_time,update_time,delete_flag,notice_node,notice_title,notice_content,notice_status,variable,scene_code,type,sms_status)
SELECT UUID_SHORT(),NOW(3),NOW(3),b'0','商品到货提醒','你登记的商品已到货',
 '你登记的「#{goods_name} / #{goods_specs}」已有库存，点击查看。库存有限，请以商品页面实时信息为准。',
 'OPEN','goods_name,goods_specs,stock_time','GOODS_ARRIVAL','MEMBER','CLOSE'
WHERE NOT EXISTS (SELECT 1 FROM li_notice_message WHERE scene_code='GOODS_ARRIVAL');


INSERT INTO li_notice_message
 (id,create_time,update_time,delete_flag,notice_node,notice_title,notice_content,notice_status,variable,scene_code,type,sms_status,sms_content)
SELECT UUID_SHORT(),NOW(3),NOW(3),b'0','缺货登记通知','缺货登记通知',
 '有客户登记缺货商品「#{goods_name} / #{goods_specs}」（SKU：#{sku_id}），请及时关注库存。',
 'OPEN','goods_name,goods_specs,sku_id','STORE_GOODS_ARRIVAL_REGISTERED','STORE','CLOSE',''
WHERE NOT EXISTS (SELECT 1 FROM li_notice_message
 WHERE scene_code='STORE_GOODS_ARRIVAL_REGISTERED');


-- 三、每分钟展开到货事件和执行通知重试，默认启用。
INSERT INTO li_timed_task (id,task_name,group_name,bean_name,method_name,cron,status,description)
SELECT 'GoodsArrivalMinuteExecute','商品到货通知维护','商品任务','goodsArrivalMinuteExecute','execute','0 * * * * ?',1,
 '每分钟展开主动补货事件，补货起24小时内发送到货站内信并重试失败任务'
WHERE NOT EXISTS (SELECT 1 FROM li_timed_task WHERE id='GoodsArrivalMinuteExecute'
 OR (bean_name IN ('goodsArrivalMinuteExecute','GoodsArrivalMinuteExecute') AND method_name='execute'));


-- 四、运营与商家商品管理菜单；仅新增菜单，不扩大角色授权。
INSERT INTO li_menu (id,create_by,create_time,delete_flag,update_by,update_time,
 description,front_route,icon,level,name,parent_id,path,sort_order,title,front_component,permission)
SELECT UUID_SHORT(),'Bulbasaur',NOW(),b'0','Bulbasaur',NOW(),
 'SKU缺货登记汇总及通知结果','goods/arrival/arrivalManage',source.icon,source.level,
 'goods-arrival',source.parent_id,'goods-arrival',COALESCE(source.sort_order,0)+0.2,'缺货登记',source.front_component,
 '/manager/goods/arrival-notice*'
FROM li_menu source
WHERE source.name='managerGoods' AND source.delete_flag=b'0'
 AND NOT EXISTS (SELECT 1 FROM li_menu target WHERE target.name='goods-arrival' OR target.front_route='goods/arrival/arrivalManage')
ORDER BY source.id LIMIT 1;

INSERT INTO li_store_menu (id,create_by,create_time,delete_flag,update_by,update_time,
 description,front_route,icon,level,name,parent_id,path,sort_order,title,permission)
SELECT UUID_SHORT(),'Bulbasaur',NOW(),b'0','Bulbasaur',NOW(),
 '本店待提醒SKU缺货登记汇总','goods/arrival/arrivalManage',source.icon,source.level,
 'goods-arrival',source.parent_id,'goods-arrival',CAST(COALESCE(source.sort_order,'0') AS DECIMAL(10,3))+0.02,
 '缺货登记','/store/goods/arrival-notice*'
FROM li_store_menu source
WHERE source.name='goods' AND source.front_route='goods/goods-seller/goods' AND source.delete_flag=b'0'
 AND NOT EXISTS (SELECT 1 FROM li_store_menu target WHERE target.name='goods-arrival' OR target.front_route='goods/arrival/arrivalManage')
ORDER BY source.id LIMIT 1;


COMMIT;

-- 五、初始化结果核对。模板已存在但未展示时，检查type及delete_flag，不在此覆盖历史配置。
SELECT id,notice_node,scene_code,type,delete_flag,notice_status
FROM li_notice_message WHERE scene_code IN ('GOODS_ARRIVAL','STORE_GOODS_ARRIVAL_REGISTERED');
SELECT id,task_name,bean_name,method_name,cron,status FROM li_timed_task
WHERE id='GoodsArrivalMinuteExecute' OR (bean_name IN ('goodsArrivalMinuteExecute','GoodsArrivalMinuteExecute') AND method_name='execute');
SELECT id,title,name,parent_id,front_route,permission,delete_flag FROM li_menu
WHERE name='goods-arrival' OR front_route='goods/arrival/arrivalManage';
SELECT id,title,name,parent_id,front_route,permission,delete_flag FROM li_store_menu
WHERE name='goods-arrival' OR front_route='goods/arrival/arrivalManage';

-- 商品菜单父级缺失时不会创建对应入口，需核对基础菜单；普通角色由管理员明确授权。
-- 初始化后重启buyer-api、manager-api加载代码与任务，发布对应客户端，后台菜单重新登录加载。
-- 初始化脚本不会恢复或补发历史通知；24小时任务有效期及站内信失败重试规则沿用业务实现。
