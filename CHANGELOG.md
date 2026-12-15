# Changelog

本文件记录 `lilishop`（Java 21 / Spring Boot 4 后端工程）的重要版本变更，遵循 [Keep a Changelog](https://keepachangelog.com/zh-CN/1.1.0/) 与 [语义化版本 2.0.0](https://semver.org/lang/zh-CN/) 规范。

## 四仓配套版本矩阵

| 发布版本 | `lilishop` | `lilishop-ui` | `lilishop-uniapp` | `docker` |
| :--- | :---: | :---: | :---: | :---: |
| **`v5.1.1`**（2026-12-15） | `5.1.1` | `5.1.1` | `5.1.1`（`versionCode: 511`） | `5.1.1` |
| **`v5.1.0`**（2026-12-07） | `5.1.0` | `5.1.0` | `5.1.0`（`versionCode: 510`） | `5.1.0` |

---

## [5.1.1] - 2026-12-15

> 本次版本重点新增店铺统一佣金模式与结算流水快照、管理端订单分包裹查询与 Webhook 审计保护，并修复订单/售后结算、提现合规、XSS 过滤与开箱部署跨域等多项核心问题。

### Added
- **店铺统一佣金模式与结算快照**：兼容按店铺统一佣金比例收取，并在结算流水中固化佣金口径与金额快照。
- **管理端订单分包裹查询**：`OrderManagerController` 新增 `/getPackage/{orderSn}` 分包裹查询接口并补齐单元测试。
- **Webhook 运维安全增强**：为管理端 Webhook 写接口补充演示站点保护与系统审计日志。

### Fixed
- **订单与售后修复**：
  - 修复 `AfterSaleOrderItemSyncSupport` 与 `OrderStatusHandlerExecute` 重复叠加子单 `refund_price` 的问题，改为完成态按已完成售后单幂等汇总实际退款金额与退款状态；
  - 修复 `AfterSaleServiceImpl` 三处退款完成路径未记录 `refund_time` 的问题；
  - 修复 `OrderMapper.queryManageByParams` 多子单 `GROUP_CONCAT` 遇 `NULL` 丢位问题并补充返回 `returnGoodsNumber`；
  - 修复 `AfterSaleQuerySupport.buildAfterSaleApplyVO` 中剩余可退商品件数被覆盖回原购买件数的问题，补充部分退货场景单元测试；
  - 修复订单列表部分发货（`PARTS_DELIVERED`）误允许取消及待自提（`STAY_PICKED_UP`）/ 待核销（`TAKE`）漏判问题，统一列表与详情取消权限判定并补齐单测。
- **提现与店铺查询修复**：
  - 微信提现接口放宽 `realName` 与 `connectNumber` 为可选参数，符合新版微信提现合规流程；
  - 修复买家端店铺列表透出已关闭与逻辑删除店铺的问题（补齐 `s.delete_flag = false` 与 `OPEN` 营业状态强制过滤，并补充单测）。
- **安全过滤与 IM 握手修复**：
  - 优化 XSS 清洗规则，定向保留无害中文全角标点并补充单元测试；
  - 修复 IM WebSocket 握手路径被 XSS 过滤器转义导致连接 `400` 的问题。
- **开箱部署体验修复**：
  - 调整默认 CORS 配置避免开箱部署跨域拦截，同时保留 `lili.security.cors.allowed-origin-patterns` 域名白名单收敛能力；
  - 修复 `DemoInterceptor` 误调静态字段 getter 导致后台演示开关不生效的问题，并将默认 `lili.system.isDemoSite` 调整为 `${LILI_IS_DEMO_SITE:false}`，避免新部署实例写接口被误拦。

---

## [5.1.0] - 2026-12-07

> 本次版本为四仓对齐里程碑版本（自 `v5.0.8` 以来累计 29+ 项工程、安全、架构与稳定性升级）。

### Added
- **SPI 插件化与模块化拆分**：
  - 将文件存储、短信、物流插件升级为 Spring Bean SPI Provider 自动发现 + 配置指纹缓存机制，并新增独立云对象存储 Starter 模块 `plugins/lilishop-plugin-oss-cloud`（`framework` 保持零云 SDK 依赖的默认 `LOCAL` 存储）。
  - 新增支付渠道注册中心 `PaymentPluginRegistry` 与商品搜索引擎 SPI `GoodsSearchEngine`。
- **Outbound Webhook 开放事件引擎**：支持 HMAC-SHA256 签名与常量时间验签、保存期与投递前防 SSRF 校验、`Redirect.NEVER`、指数退避重试及管理端 `/manager/setting/webhook` 死信重放。
- **异步消息可靠投递与死信运维**：
  - `LiliMessageTemplate` 新增发送端 3 次短退避重试与有界本地补偿队列（按需懒启动 5 秒周期补发）；
  - `QueueMessage` 与 `RedisQueueConsumer` 新增死信异常摘要与失败时间元数据；
  - 新增管理端 `/manager/setting/mq` 运行概览、死信分页、基于 Redis Lua 的单条/批量原子重放及手动补发接口。
- **业务与可观测能力**：
  - 新增百望云电子发票接入、配置与异步同步任务；
  - 新增全链路 `TraceId` 透传（MDC + `X-Trace-Id` 响应头 + `ResultMessage.traceId`）、30s 优雅停机、K8s `liveness`/`readiness` 探针及按需开启的 Prometheus 指标与结构化 JSON 日志；
  - `DynamicTaskManager` 接入 Redisson 分布式锁、防时钟漂移冷却窗与跨节点 Pub/Sub 同步；
  - 新增统一多阶段 Java 21 `Dockerfile`、JaCoCo 覆盖率 Profile、Spotless/Checkstyle 质量门禁及 CodeQL / Trivy 安全扫描 CI；
  - 补齐标准 Apache-2.0 开源治理套件（`NOTICE`、`CONTRIBUTING.md`、`SECURITY.md`、`CODE_OF_CONDUCT.md`、Issue/PR 模板与 Dependabot）。

### Security
- **生产配置与鉴权加固**：
  - `application-prod.yml` 全面改为 `${ENV_VAR:...}` 环境变量注入并新增 `ProductionSecurityGuard`（`prod` Profile 下拦截空/弱密钥与默认密码），清除硬编码公网与内网 IP；
  - 外置 CORS 白名单、收紧三端兜底安全链、关闭 `im-api` 生产 Swagger、修复 `UserContext` Redis 异常 Fail-Open 与 `LoginFailLimitSupport` 原子防爆破；
  - 管理端/商家端默认切换为 2 小时 AccessToken + 7 天单次轮换 RefreshToken；IM WebSocket 鉴权从 URL 路径迁移至首帧 `AUTH` 握手与请求头/子协议；
  - MinIO 自动建桶收紧为最小权限只读策略；`RedisCache` 淘汰阻塞 `KEYS` 扫描并改为 Lua 原子 `INCR + EXPIRE`；
  - 开启三端 `server.forward-headers-strategy: native`（Tomcat `RemoteIpValve`），统一 `IpUtils` / `IpKit` 仅读取容器解析后的 `remoteAddr` 防代理头伪造；
  - 增强 `@LimitPoint`（支持 `USER` 维度、`@Repeatable` 多维度叠加、只读 SpEL `keyExpression` 与 `failOpen` 降级策略），覆盖短信、认证、下单、领券、兑券、抽奖、提现充值与到货登记共 29 个高风险接口，并将 `LIMIT_ERROR` 映射为 HTTP `429`。

### Changed & Fixed
- 统一 `ResultCode` 消除 24 组重复数字错误码，规范全局异常与鉴权 HTTP 状态码（`401`/`403`/`429`/`500`）并升级 OpenAPI 3.1 元信息与鉴权声明。
- `SystemLogAspect` 移除 `ThreadLocal` 改为 `@Around` 局部计时，消除异常路径线程状态泄漏。
- 修正 `spring-boot-starter-test` 作用域避免打入生产 Fat JAR；清理失效 SDK 并将 `tencentcloud-sdk-java` 拆分为 `live` / `sms` 模块（单包减重约 38.5 MB）；全量迁移 Gson 至 Spring Boot 4 原生 Jackson 3 `JsonUtil`；升级 `POI 5.5.1`、`aliyun-sdk-oss 3.18.5`、`alipay-sdk-java 4.40.1107.ALL`。
- 将数据库升级 SQL 统一收口至 `docker` 仓库单一真相源，保持 `lilishop` 纯 Java 工程。
- 全仓收敛为单构造器注入（0 `@Autowired`），全模块单元测试提升至 1,687 项全部通过。
