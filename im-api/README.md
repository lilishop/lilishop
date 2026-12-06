### IM 配置文档

#### WebSocket 鉴权说明（已移除 URL 中的 Token）
- WebSocket 统一连接路径为 `/lili/webSocket`（**不再支持** `/lili/webSocket/{accessToken}`），防止访问令牌暴露在 Nginx/代理访问日志与浏览器历史中。
- 认证方式（二选一）：
  1. **首帧握手（推荐，全端通用）**：建连后 5 秒内发送首帧 `{"operation_type":"AUTH","context":"<accessToken>"}`，服务端校验通过后回发 `{"messageResultType":"AUTH_SUCCESS","result":"ok"}`；
  2. **握手请求头 / 子协议**：在升级请求携带 `accessToken: <token>`、`Authorization: Bearer <token>` 或 `Sec-WebSocket-Protocol: lilishop-im, lilishop-auth.<token>`。

#### websocket连接中，ws=http协议，wss=https协议，在前端配置时也许注意同步修改（PS：微信小程序只支持https）

微信小程序配置需额外配置：前往微信平台，登陆自己的小程序
https://mp.weixin.qq.com/ 

配置内容：开发 -> 开发设置 -> 服务器域名 -> socket 合法域名，添加 All-In-One 对外统一域名，例如 `https://shop.example.com`。

##### https NGINX配置参考

```
server {
listen       443 ssl;
ssl_certificate "/etc/nginx/ssl/pickmall.cn.pem";
ssl_certificate_key "/etc/nginx/ssl/pickmall.cn.key";
ssl_session_cache shared:SSL:1m;
ssl_session_timeout  10m;
ssl_ciphers HIGH:!aNULL:!MD5;
ssl_prefer_server_ciphers on;
include /etc/nginx/default.d/*.conf;
server_name  shop.example.com;

location / {
           proxy_http_version 1.1;
           proxy_set_header Upgrade $http_upgrade;
           proxy_set_header Connection "Upgrade";
           proxy_set_header X-real-ip $remote_addr;
           proxy_set_header X-Forwarded-For $remote_addr;
           proxy_pass http://127.0.0.1:8080/lili/webSocket;
     }
}
```

##### http 参考配置

```
server {
listen       8885;
ssl_session_cache shared:SSL:1m;
ssl_session_timeout  10m;
ssl_ciphers HIGH:!aNULL:!MD5;
ssl_prefer_server_ciphers on;
include /etc/nginx/default.d/*.conf;
server_name  shop.example.com;

location / {
           proxy_http_version 1.1;
           proxy_set_header Upgrade $http_upgrade;
           proxy_set_header Connection "Upgrade";
           proxy_set_header X-real-ip $remote_addr;
           proxy_set_header X-Forwarded-For $remote_addr;
           proxy_pass http://127.0.0.1:8080/lili/webSocket;
     }
}
```
