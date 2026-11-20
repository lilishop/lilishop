-- 运营 > 楼层装修 > 支付成功页菜单。配置复用li_setting，由首次保存创建，不覆盖任何已有配置。
-- @author Bulbasaur
-- @since 2026-11-19
-- 在已有Lilishop业务库内执行，无库名及USE；可重复执行，不修改li_role_menu或扩大授权。
-- 本脚本仅包含菜单DML，无业务数据迁移；旧订单、支付、退款与结算数据保持原值。

INSERT INTO li_menu
    (id, create_by, create_time, delete_flag, update_by, update_time,
     description, front_route, icon, level, name, parent_id, path, sort_order,
     title, front_component, permission)
SELECT 2122800000000000001, 'Bulbasaur', NOW(), b'0', 'Bulbasaur', NOW(),
       '配置支付成功页推荐商品与推广入口', 'promotions/payment-success/index', decoration.icon, 2,
       'payment-success-settings', CAST(decoration.id AS CHAR), 'payment-success-settings',
       4.0, '支付成功页', NULL, '/manager/payment/success-page/**'
FROM li_menu decoration
INNER JOIN li_menu operate ON CAST(operate.id AS CHAR) = decoration.parent_id
WHERE decoration.title = '楼层装修' AND decoration.level = 1 AND decoration.delete_flag = b'0'
  AND operate.name = 'operate' AND operate.delete_flag = b'0'
  AND NOT EXISTS (SELECT 1 FROM li_menu target WHERE target.name = 'payment-success-settings')
LIMIT 1;

-- 验证应返回一行，菜单路径为「运营 > 楼层装修 > 支付成功页」。
-- 若未插入，请确认运营模块下已有「楼层装修」二级分组，不自动创建分组或扩大角色授权。
SELECT operate.title AS module_title, decoration.title AS group_title,
    page.id, page.title, page.parent_id, page.front_route, page.permission
FROM li_menu page
INNER JOIN li_menu decoration ON CAST(decoration.id AS CHAR) = page.parent_id
INNER JOIN li_menu operate ON CAST(operate.id AS CHAR) = decoration.parent_id
WHERE page.name = 'payment-success-settings' AND page.delete_flag = b'0';
