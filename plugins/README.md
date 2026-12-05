<!--
  Lilishop SPI 插件扩展与 Outbound Webhook 开发者实战指南
  @author Bulbasaur
  @since 2026-12-05
-->
# Lilishop 插件扩展与 Outbound Webhook 开发指南

Lilishop 采用 **Spring Boot AutoConfiguration + SPI 注册中心** 架构：核心模块 `framework` 仅保留零外部中间件依赖的基础能力（本地存储、MySQL 搜索等），所有云对象存储、短信、物流、支付渠道及外部搜索引擎均可通过独立 Maven Starter **零修改核心代码** 接入。

---

## 一、5 分钟编写自定义对象存储插件（以 AWS S3 / Cloudflare R2 为例）

1. **创建独立 Maven 模块**（如 `lilishop-plugin-oss-s3`），依赖 `cn.lili:framework` 与对应云 SDK（可参考内置示例 [lilishop-plugin-oss-cloud](./lilishop-plugin-oss-cloud/pom.xml)）。
2. **实现 `FilePlugin` 与 `FilePluginProvider`**（建议复用线程安全客户端，并在 `close()` 中释放连接池）：
   ```java
   public class S3FilePluginProvider implements FilePluginProvider {
       @Override
       public String type() {
           return "AWS_S3"; // 大小写无关，无需修改 OssEnum
       }

       @Override
       public FilePlugin create(OssSetting setting) {
           // 自定义参数可从 setting.getExtra() 读取，无需修改 OssSetting 类
           return new S3FilePlugin(setting);
       }
   }
   ```
3. **注册 Spring Boot 自动装配**：
   在 `src/main/resources/META-INF/spring/org.springframework.boot.autoconfigure.AutoConfiguration.imports` 中写入你的 `@AutoConfiguration` 类全限定名，暴露 `FilePluginProvider` Bean。
4. **启用插件**：在 `buyer-api` / `manager-api` / `im-api` 的 `pom.xml` 引入该 Starter，并将 `li_setting` 中 `OSS_SETTING` 的 `type` 设为 `"AWS_S3"` 即可；`FilePluginFactory` 会按配置指纹自动缓存并在配置变更或停机时安全调用旧实例 `close()`。

> **短信 / 物流插件** 采用完全一致的 SPI 范式：分别实现 `SmsPluginProvider`（`cn.lili.modules.sms.plugin`）或 `LogisticsPluginProvider`（`cn.lili.modules.logistics`）并注册为 Spring Bean，配置透传字段同样位于 `SmsSetting#extra` / `LogisticsSetting#extra`。

---

## 二、零改动接入自定义支付渠道（以 Stripe / PayPal 为例）

1. 实现 `cn.lili.modules.payment.kit.Payment` 并注册为 Spring `@Component`（或通过 Starter `@AutoConfiguration` 暴露）：
   ```java
   @Component
   public class StripePaymentPlugin implements Payment {
       @Override
       public String paymentCode() {
           return "STRIPE"; // 无需修改 PaymentMethodEnum
       }

       @Override
       public String paymentDisplayName() {
           return "Stripe";
       }
       // 按需覆写 h5pay / nativePay / notify / refund / query / close / transfer
   }
   ```
2. `PaymentPluginRegistry` 会自动发现该 Bean 并接管：
   - 支付入口：`/buyer/payment/cashier/pay/STRIPE/{paymentClient}`
   - 同步/异步回调：`/buyer/payment/cashier/callback/STRIPE`、`/buyer/payment/cashier/notify/STRIPE`
   - 退款通知：`/buyer/payment/cashierRefund/notify/STRIPE`
   - 售后退款、主动查单与提现打款均自动按 `STRIPE` 路由。
3. 在后台 `PAYMENT_SUPPORT` 设置中为目标客户端开启 `"STRIPE"` 即可上线。

---

## 三、替换商品搜索引擎（以 Meilisearch / Elasticsearch 为例）

1. 实现 `cn.lili.modules.search.spi.GoodsSearchEngine` 并注册为 Spring Bean：
   ```java
   @Component
   public class MeilisearchGoodsSearchEngine implements GoodsSearchEngine {
       @Override
       public String engineName() {
           return "meilisearch";
       }
       // 实现 searchGoodsByPage / getSelector / getGoodsBySkuIds / getGoodsById 及 indexGoods / deleteGoods
   }
   ```
2. 在配置文件中切换引擎开关（默认 `mysql`）：
   ```yaml
   lili:
     search:
       engine: meilisearch
   ```
3. `DelegatingGoodsSearchService`（`@Primary`）会自动将全站 `GoodsSearchService` 流量切换至新引擎，核心模块保持零外部搜索中间件依赖。

---

## 四、接入 Outbound Webhook（零代码对接 ERP / WMS / CRM）

### 1. 初始化数据库与管理接口
执行 `docker` 仓库中的可重入升级脚本 `docker/init/mysql/patches/2026-12-05-outbound-webhook.sql`（全新 Docker 启动会自动应用，存量库可执行 `node scripts/apply-sql-patches.mjs`）后，可通过运营端接口 `/manager/setting/webhook` 管理订阅端点：
- `GET /events`：查询标准事件编码（`order.created`、`order.paid`、`order.shipped`、`order.completed`、`order.cancelled`、`after_sale.updated`、`after_sale.refunded`、`webhook.ping`，支持 `*` 通配订阅）
- `POST /endpoints`、`PUT /endpoints/{id}`、`DELETE /endpoints/{id}`：维护端点（密钥留空自动生成 `whsec_*`，列表接口自动脱敏）
- `POST /endpoints/{id}/ping`：同步发起连通性测试
- `GET /deliveries`、`POST /deliveries/{id}/replay`：查询投递日志与一键重放死信（`DEAD`）

### 2. 请求头与 HMAC-SHA256 验签规范
每次投递均发送 `POST application/json; charset=UTF-8`，并附带以下请求头：
- `X-Lilishop-Event`：标准事件编码（如 `order.paid`）
- `X-Lilishop-Delivery-Id`：唯一投递 ID（接收端用于幂等去重）
- `X-Lilishop-Timestamp`：秒级 Unix 时间戳（接收端建议拒绝偏差超过 5 分钟的重放请求）
- `X-Lilishop-Signature`：格式为 `sha256=<lowercase-hex>`，对 `"{timestamp}.{rawBody}"` 计算 HMAC-SHA256

Java 接收端可直接复用 `WebhookSigner.verify(secret, timestamp, rawBody, signatureHeader)`；Node.js 接收端示例：
```js
import crypto from 'node:crypto';

function verifyLilishopWebhook(secret, timestamp, rawBody, signatureHeader) {
  const expected = 'sha256=' + crypto
    .createHmac('sha256', secret)
    .update(`${timestamp}.${rawBody}`, 'utf8')
    .digest('hex');
  return crypto.timingSafeEqual(Buffer.from(expected), Buffer.from(signatureHeader || ''));
}
```

### 3. 安全与重试约束
- **防 SSRF**：端点保存与每次投递前均执行 DNS 复核，默认拒绝内网/回环/云元数据（如 `169.254.169.254`）/CGNAT/ULA 地址，且 HTTP 客户端强制禁用 302 重定向；仅本地联调可显式设置 `lili.webhook.allow-private-addresses=true`。
- **指数退避重试**：非 2xx 或网络异常按 `10s / 60s / 300s` 自动重试（由 `WebhookRetryTaskExecute` 每分钟扫描），耗尽后进入 `DEAD` 死信态等待人工重放，绝不阻塞下单、支付或售后主链路。
