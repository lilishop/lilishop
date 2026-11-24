## PS:数据库位置

点击跳转 https://gitee.com/beijing_hongye_huicheng/docker/tree/master/init/mysql 这里有与tag版本一致的sql，根据tag获取sql，如果使用master代码，则需要在lilishop项目根目录的update-sql目录中，获取对应的升级sql。


使用master分支代码时，可能会无法运行，执行完初始化sql之后需要执行当前目录下'versiontXXXXtoMASTER.sql'。

## 抽奖活动及活动商品结算升级

统一执行 [2026-11-24-lottery-upgrade.sql](update-sql/2026-11-24-lottery-upgrade.sql)，包含积分抽奖、商品领奖、站内信提醒、商品结算及流水活动金额合并。已执行过原三份脚本中部分步骤的环境，也使用这一份脚本继续升级。

升级前备份并停止旧版 API 及流水写入任务。脚本校验并迁移积分、砍价、抽奖金额后，删除流水表的三个旧金额列；账单分类汇总及商家应结金额不变。冲突数据会列出流水 ID 并中止，不能将多个旧金额直接相加处理。DDL 不能整份事务回滚。

迁移后按付款、退款和活动类型核对金额，再启动配套新版本并重新构建管理端、商家端。脚本支持重复执行，不会用旧列覆盖已有统一金额；未完成迁移时不要切换新服务。
