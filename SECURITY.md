# 安全策略（Security Policy）

## 支持的版本

当前安全修复与加固持续合入以下主干分支，请始终保持在最新提交或最新稳定版本：

| 分支 / 版本 | 是否提供安全修复 |
| :--- | :---: |
| `master`（Spring Boot 4 / Java 21 / Vue 3） | ✅ 支持 |
| 历史旧分支 / 已归档版本 | ❌ 不再维护 |

## 报告安全漏洞

**请勿通过公开的 GitHub / Gitee Issue、Pull Request 或公开交流群披露未修复的安全漏洞。**

如发现潜在安全风险（包括但不限于鉴权绕过、越权访问、SQL 注入、SSRF、XSS、敏感信息泄露或依赖高危 CVE），请通过以下私密渠道联系维护团队：

1. **GitHub 私有漏洞报告（推荐）**：在对应仓库页面点击 `Security -> Advisories -> Report a vulnerability` 提交私密安全通告。
2. **官方支持渠道**：通过 [官方网站](https://pickmall.cn) 或 [官方在线客服](https://work.weixin.qq.com/kfid/kfc4d8dc24a73c15f44) 注明「安全漏洞私密上报」转接研发安全负责人。

请在报告中尽量提供：
- 受影响的仓库、模块路径与版本/提交哈希；
- 漏洞类型、影响范围与最小复现步骤（PoC）；
- 如已有修复建议或补丁思路，欢迎一并附上。

维护团队在收到有效报告后会尽快确认、评估影响等级并协调修复与披露时间，避免在修复发布前公开利用细节。

## 生产部署安全基线

在将 Lilishop 部署到生产环境前，请务必完成以下检查：

1. **强制启用生产 Profile 与独立密钥**：启动后端时使用 `--spring.profiles.active=prod`，并通过环境变量注入至少 32 字节的高熵随机 `LILI_JWT_SECRET`（`ProductionSecurityGuard` 会在缺失或使用默认值时拒绝启动）。
2. **替换所有默认凭据**：修改 MySQL、Redis 及后台默认管理员账号密码，并确保 MySQL/Redis 仅监听内网，不直接暴露至公网。
3. **严格隔离密钥与代码仓库**：云存储、微信支付、支付宝、短信及第三方 SDK 密钥仅在运营后台系统设置或运行期环境变量中配置，切勿提交到 Git 仓库。
4. **全站 HTTPS 与安全通信**：生产环境通过反向代理启用 TLS（HTTPS / WSS），IM WebSocket 使用 `/lili/webSocket` 首帧 `AUTH` 握手鉴权，避免在 URL 或访问日志中泄露 Token。
5. **保持依赖更新**：关注本仓库 Dependabot 与安全扫描工作流（`.github/workflows/security.yml`）告警并及时升级存在已知漏洞的依赖。
