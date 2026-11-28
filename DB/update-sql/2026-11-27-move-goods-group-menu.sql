-- 将运营后台「商品分组」菜单迁移至「商品管理」二级菜单下。
-- @author Bulbasaur
-- @since 2026-11-27
-- 仅调整 li_menu 中「商品分组」的父级菜单、层级与排序，不修改 li_role_menu，不扩大角色授权。
-- 不写死库名、不自行增加 USE，请先在客户端选择目标数据库；支持重复执行，已在目标父级下时不会覆盖既有排序。

START TRANSACTION;

UPDATE li_menu target
INNER JOIN (
    SELECT
        source.parent_id AS target_parent_id,
        source.level AS target_level,
        COALESCE(MAX(sibling.sort_order), 0) + 1 AS next_sort_order
    FROM li_menu source
    LEFT JOIN li_menu sibling
        ON sibling.parent_id = source.parent_id
        AND sibling.delete_flag = b'0'
        AND sibling.name <> 'managerGoodsGroup'
        AND sibling.front_route <> 'goods/group/index'
    WHERE source.name = 'managerGoods'
      AND source.delete_flag = b'0'
    GROUP BY source.parent_id, source.level
    LIMIT 1
) resolved
SET target.parent_id = resolved.target_parent_id,
    target.level = resolved.target_level,
    target.sort_order = resolved.next_sort_order,
    target.description = '商品-商品管理子菜单-商品分组',
    target.update_by = 'Bulbasaur',
    target.update_time = NOW()
WHERE target.delete_flag = b'0'
  AND (target.name = 'managerGoodsGroup' OR target.front_route = 'goods/group/index')
  AND target.parent_id <> resolved.target_parent_id;

COMMIT;

-- 迁移结果核对：确认「商品分组」已归属到「商品管理」二级菜单下
SELECT
    m.id,
    m.title,
    m.name,
    m.parent_id,
    p.title AS parent_title,
    m.level,
    m.sort_order,
    m.path,
    m.front_route,
    m.delete_flag
FROM li_menu m
LEFT JOIN li_menu p ON CAST(p.id AS CHAR) = m.parent_id
WHERE m.name = 'managerGoodsGroup'
   OR m.front_route = 'goods/group/index';
