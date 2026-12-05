# 数据库脚本说明

本仓库（`lilishop`）保持为纯 Java 后端工程，**所有数据库初始化脚本与增量升级 SQL 均统一收口维护在配套的 `docker` 仓库中**（单一真相源，不再在本仓库重复存放 `.sql` 文件）：

- 仓库地址：<https://gitee.com/beijing_hongye_huicheng/docker/tree/master/init/mysql>
- **基线建库脚本**：`docker/init/mysql/01_lilishop.sql`（含完整表结构与脱敏默认种子数据，`OSS_SETTING=LOCAL`）
- **基线后增量补丁**：`docker/init/mysql/patches/`（Docker 首次建库由 `999_apply_patches.sh` 自动顺序应用；已有老库可通过 `docker/scripts/apply-sql-patches.mjs` 一键顺序升级）
- **历史升级归档（`2026-06-10`～`2026-12-03`）**：`docker/init/mysql/archive/`（仅用于 `2026-12-05` 之前的老库按需升级，全新安装无需执行）
- **演示数据手动清理脚本**：`docker/scripts/cleanup_demo_data.sql`（手动运维脚本，执行前请先备份）

## 常用升级命令（在 `docker` 仓库根目录执行）

```bash
# 1. 预览待应用的基线后增量补丁
node scripts/apply-sql-patches.mjs --dry-run

# 2. 对运行中的 MySQL 容器顺序应用基线后补丁
MYSQL_ROOT_PASSWORD=lilishop node scripts/apply-sql-patches.mjs --container mysql -d lilishop

# 3. 若存量库早于 2026-12-05，按日期筛选历史归档 + 最新补丁
node scripts/apply-sql-patches.mjs --include-archive --since 2026-11-20 --dry-run
```

## 特别提示：抽奖活动及活动商品结算升级

老库若跨版本升级至包含 `docker/init/mysql/archive/2026-11-24-lottery-upgrade.sql` 的版本，请统一执行该脚本（包含积分抽奖、商品领奖、站内信提醒、商品结算及流水活动金额合并；已执行过原三份拆分脚本部分步骤的环境同样可直接继续执行）。

升级前请务必备份数据库并停止旧版 API 及流水写入任务。脚本校验并迁移积分、砍价、抽奖金额后，会删除流水表的三个旧金额列；账单分类汇总及商家应结金额不变。若存在冲突数据，脚本会列出流水 ID 并中止，不能将多个旧金额直接相加处理；由于包含 DDL，不能以单事务整体回滚。迁移后请按付款、退款和活动类型核对金额，再启动配套新版本并重新构建管理端、商家端。
