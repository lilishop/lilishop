-- ============================================================================
-- 用途：在管理端财务中心（financeCenter）下新增「发票管理」二级菜单（可重复执行）
-- 作者：Bulbasaur
-- 日期：2026-12-03
-- 说明：仅维护 li_menu，不顺带写入 li_role_menu 或扩大非超管角色授权；不写死库名。
-- ============================================================================

INSERT INTO `li_menu` (
    `id`, `create_by`, `create_time`, `delete_flag`, `update_by`, `update_time`,
    `front_route`, `level`, `name`, `parent_id`, `path`,
    `sort_order`, `title`, `permission`
)
SELECT
    '1996010100000000007', 'admin', NOW(), b'0', 'admin', NOW(),
    'finance/receipt', 2, 'finance-receipt', '1996010100000000001', 'finance-receipt',
    5, '发票管理', '/manager/trade/receipt*'
FROM DUAL
WHERE NOT EXISTS (
    SELECT 1 FROM `li_menu` WHERE `id` = '1996010100000000007' OR `name` = 'finance-receipt'
);
