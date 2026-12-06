## 变更摘要

<!-- 简述本次 PR 解决的问题、改动原因及核心实现 -->

## 变更类型

- [ ] Bug 修复（`fix`）
- [ ] 新功能（`feat`）
- [ ] 代码重构 / 性能优化（`refactor` / `perf`）
- [ ] 测试补充（`test`）
- [ ] 文档 / 工程配置更新（`docs` / `chore` / `ci`）

## 关联 Issue 与跨仓库依赖

- 关联 Issue：`#`
- 是否需要配套数据库 SQL 补丁（统一维护在 `docker/init/mysql/patches/`）：[ ] 是（请附 PR 链接） / [ ] 否
- 是否需要配套 `lilishop-ui` / `lilishop-uniapp` 变更：[ ] 是（请附 PR 链接） / [ ] 否

## 验证与自查清单

- [ ] 本地已执行 `mvn -B -pl buyer-api,manager-api,im-api -am test -DskipTests=false` 且全部通过
- [ ] 涉及权限、金额、状态机、幂等或并发的逻辑已补充单元测试
- [ ] 未提交真实密码、JWT 密钥、云存储 AK/SK、证书或硬编码内网 IP
- [ ] 已同步更新必要的注释、OpenAPI 注解或文档
