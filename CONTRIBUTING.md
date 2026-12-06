# 贡献指南（Contributing to Lilishop）

感谢你关注并愿意参与 **Lilishop（`lilishop` 后端服务）** 的共建！无论你是提交 Bug 修复、补充单元测试、优化文档还是贡献新插件，请先阅读以下约定。

## 1. 开发环境准备

- **JDK 21**（确保 `JAVA_HOME` 与 `PATH` 均指向 JDK 21）
- **Apache Maven 3.8+**（推荐 3.9+，`mvn -v` 绑定的 Java 须为 21）
- **MySQL 8.0+** 与 **Redis 7.0+**（推荐使用配套 [`docker`](https://gitee.com/beijing_hongye_huicheng/docker) 仓库一键启动：`cd docker && docker compose up -d`）

## 2. 本地构建与测试

```bash
# 全量编译打包（跳过测试）
mvn clean package -DskipTests

# 运行核心服务端单元测试（根 pom 默认跳过单测，请显式传入 -DskipTests=false）
mvn -B -pl buyer-api,manager-api,im-api -am test -DskipTests=false

# 单独验证官方云存储插件模块
mvn -B -pl plugins/lilishop-plugin-oss-cloud -am test -DskipTests=false
```

- 启动后端前请确认已通过 `docker` 仓库初始化数据库基线（`01_lilishop.sql` 及 `patches/`）。
- 本地开发使用 `--spring.profiles.active=dev`；生产配置验证需提供 32 字节以上的 `LILI_JWT_SECRET` 及数据库/Redis 环境变量（`ProductionSecurityGuard` 会在生产配置缺失时拒绝启动）。

## 3. 代码与数据库约定

1. **后端纯 Java、SQL 统一归口 `docker` 仓库**：
   - `lilishop` 仓库不再新增或维护业务建库/升级 `.sql` 文件（单元测试夹具除外）。
   - 若你的改动涉及表结构、索引、菜单或系统设置变更，请在配套 `docker` 仓库新增幂等补丁 `docker/init/mysql/patches/YYYY-MM-DD-<topic>.sql`（不写死库名、不写 `USE`，可重复安全执行），并在 PR 描述中关联该 SQL 补丁。
2. **安全与密钥卫生**：
   - 切勿提交真实数据库密码、Redis 密码、JWT 密钥、云存储 AK/SK、微信支付证书、真实 JWT Token 或内网固定 IP；本地地址统一使用占位符环境变量（如 `LILI_*`）并默认回落 `127.0.0.1`。
3. **测试与质量**：
   - 涉及权限校验、状态流转、金额精度、幂等重试、Webhook 签名或定时任务的改动，请补充对应的单元测试并确认全量测试通过。
   - 优先复用 `framework` 中已有 Service、SPI（存储 / 短信 / 物流 / 支付）与配置枚举，避免重复造轮子。

## 4. 提交规范与 PR 流程

1. Fork 本仓库并基于 `master` 分支切出特性或修复分支（如 `feat/webhook-retry`、`fix/order-refund-idempotency`）。
2. 遵循 [Conventional Commits](https://www.conventionalcommits.org/) 风格编写 Commit 信息：
   - `feat(模块): 新增功能说明`
   - `fix(模块): 修复问题描述`
   - `refactor(模块): 重构说明`
   - `test(模块): 测试补充说明`
   - `docs: 文档更新说明`
   - `chore / ci: 工程与流水线维护`
3. 提交 PR 前请自查：
   - [ ] 本地执行 `mvn -B -pl buyer-api,manager-api,im-api -am test -DskipTests=false` 全部通过
   - [ ] 无真实密钥、内网 IP 或无关临时文件混入提交
   - [ ] 若含数据库变更，已在 `docker` 仓库补充幂等 SQL 补丁并在 PR 中说明
   - [ ] 已同步更新必要的接口注释、OpenAPI 注解或 README 文档

## 5. 许可协议与行为准则

- 向本项目提交的所有贡献均默认遵循 [Apache-2.0](./LICENSE) 开源协议（Inbound = Outbound）。
- 请在所有社区交流中遵守 [行为准则](./CODE_OF_CONDUCT.md)。
