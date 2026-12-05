-- Outbound Webhook 订阅端点表、投递记录表及失败退避重试定时任务初始化脚本；作者 Bulbasaur；创建日期 2026-12-05。
-- 先选择目标数据库，再在部署新版本服务前执行；重复执行仅补齐缺失表与定时任务，不覆盖已有端点或历史投递数据。
-- 注意：DDL 语句在 MySQL 中可能隐式提交，整份脚本无法通过单个事务整体回滚。
SET NAMES utf8mb4;

CREATE TABLE IF NOT EXISTS `li_webhook_endpoint` (
    `id` varchar(64) NOT NULL COMMENT '主键 ID',
    `create_by` varchar(64) DEFAULT NULL COMMENT '创建人',
    `create_time` datetime DEFAULT NULL COMMENT '创建时间',
    `update_by` varchar(64) DEFAULT NULL COMMENT '更新人',
    `update_time` datetime DEFAULT NULL COMMENT '更新时间',
    `delete_flag` bit(1) DEFAULT b'0' COMMENT '删除标志（0 未删除，1 已删除）',
    `name` varchar(64) NOT NULL COMMENT '订阅端名称（如 ERP、WMS、CRM）',
    `url` varchar(512) NOT NULL COMMENT '回调目标 URL（仅允许公网 http/https）',
    `secret` varchar(128) NOT NULL COMMENT 'HMAC-SHA256 签名密钥',
    `subscribed_events` varchar(512) NOT NULL COMMENT '订阅事件编码列表（逗号分隔或 *）',
    `enabled` bit(1) NOT NULL DEFAULT b'1' COMMENT '是否启用（1 启用，0 停用）',
    `timeout_ms` int NOT NULL DEFAULT 5000 COMMENT '单次请求超时时间（毫秒）',
    `max_retries` int NOT NULL DEFAULT 3 COMMENT '最大自动重试次数（0-6）',
    `remark` varchar(255) DEFAULT NULL COMMENT '备注说明',
    PRIMARY KEY (`id`),
    KEY `idx_webhook_endpoint_enabled` (`enabled`, `delete_flag`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci COMMENT='Outbound Webhook 订阅端点配置表';

CREATE TABLE IF NOT EXISTS `li_webhook_delivery` (
    `id` varchar(64) NOT NULL COMMENT '投递记录主键 ID（透传至 X-Lilishop-Delivery-Id）',
    `create_by` varchar(64) DEFAULT NULL COMMENT '创建人',
    `create_time` datetime DEFAULT NULL COMMENT '创建时间',
    `update_by` varchar(64) DEFAULT NULL COMMENT '更新人',
    `update_time` datetime DEFAULT NULL COMMENT '更新时间',
    `delete_flag` bit(1) DEFAULT b'0' COMMENT '删除标志（0 未删除，1 已删除）',
    `endpoint_id` varchar(64) NOT NULL COMMENT '关联 li_webhook_endpoint.id',
    `endpoint_url` varchar(512) NOT NULL COMMENT '投递时目标回调 URL 快照',
    `event_type` varchar(64) NOT NULL COMMENT '标准事件编码（如 order.paid）',
    `business_key` varchar(128) DEFAULT NULL COMMENT '关联业务单号（如订单号、售后单号）',
    `payload` mediumtext NOT NULL COMMENT 'JSON 事件载荷快照',
    `status` varchar(16) NOT NULL COMMENT '投递状态：PENDING/SUCCESS/RETRYING/DEAD',
    `attempt_count` int NOT NULL DEFAULT 0 COMMENT '已尝试投递次数',
    `max_retries` int NOT NULL DEFAULT 3 COMMENT '最大重试次数快照',
    `next_retry_time` datetime DEFAULT NULL COMMENT '下次指数退避重试时间',
    `last_http_status` int DEFAULT NULL COMMENT '最近一次 HTTP 响应状态码',
    `last_response_body` varchar(512) DEFAULT NULL COMMENT '最近一次响应体摘要（截断 500 字符）',
    `last_error` varchar(512) DEFAULT NULL COMMENT '最近一次失败异常摘要',
    `delivered_time` datetime DEFAULT NULL COMMENT '最终投递成功时间',
    PRIMARY KEY (`id`),
    KEY `idx_webhook_delivery_retry` (`status`, `next_retry_time`),
    KEY `idx_webhook_delivery_endpoint` (`endpoint_id`, `create_time`),
    KEY `idx_webhook_delivery_biz` (`business_key`, `event_type`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci COMMENT='Outbound Webhook 事件投递记录与死信表';

-- 幂等注册 Outbound Webhook 失败退避重试定时任务（每分钟扫描一次，不覆盖已有调度配置）
INSERT INTO `li_timed_task` (
    `id`, `task_name`, `group_name`, `description`, `bean_name`, `method_name`, `cron`, `status`, `create_time`, `delete_flag`
)
SELECT
    'WebhookRetryTaskExecute',
    'Webhook失败投递重试',
    '开放平台',
    '每分钟扫描处于 RETRYING 且到达退避时间的 Outbound Webhook 记录并重新投递',
    'webhookRetryTaskExecute',
    'execute',
    '0 * * * * ?',
    b'1',
    NOW(),
    b'0'
WHERE EXISTS (
    SELECT 1 FROM information_schema.TABLES
    WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = 'li_timed_task'
)
AND NOT EXISTS (
    SELECT 1 FROM `li_timed_task` WHERE `id` = 'WebhookRetryTaskExecute'
);
