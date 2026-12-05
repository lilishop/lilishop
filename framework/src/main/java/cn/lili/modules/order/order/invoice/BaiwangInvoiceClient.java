package cn.lili.modules.order.order.invoice;

import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.http.HttpRequest;
import cn.hutool.http.HttpResponse;
import cn.hutool.json.JSONArray;
import cn.hutool.json.JSONObject;
import cn.hutool.json.JSONUtil;
import cn.lili.cache.Cache;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.system.entity.dto.ElectronicInvoiceSetting;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;

import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.TreeMap;
import java.util.UUID;

/**
 * 百望云小微电子发票 HTTP POST 客户端，零私有 SDK 依赖直接对接开放平台 6.0 协议。
 * 统一处理：
 * 1. OAuth Token 获取、Redis 缓存（预留安全提前量）与 refresh_token 刷新；
 * 2. 业务请求公共参数排序、MD5 大写签名与 token 失效（code=100002）自动重试一次；
 * 3. 开具蓝票、查询开票结果、失败重推开具、快捷冲红 4 个核心接口。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class BaiwangInvoiceClient {

    /** 百望 API 协议版本 */
    private static final String API_VERSION = "6.0";
    /** 响应格式 */
    private static final String FORMAT_JSON = "json";
    /** 默认同步调用类型 */
    private static final String TYPE_SYNC = "sync";
    /** 获取/刷新令牌接口名 */
    private static final String METHOD_OAUTH_TOKEN = "baiwang.oauth.token";
    /** 发票开具接口名 */
    private static final String METHOD_INVOICE = "baiwang.s.outputinvoice.invoice";
    /** 开票结果查询接口名 */
    private static final String METHOD_QUERY = "baiwang.s.outputinvoice.query";
    /** 开票失败重推接口名 */
    private static final String METHOD_RETRY = "baiwang.s.outputinvoice.retry";
    /** 快捷冲红接口名 */
    private static final String METHOD_FAST_RED = "baiwang.s.outputinvoice.fastRed";
    /** Redis 缓存键：百望 access_token */
    public static final String CACHE_KEY_ACCESS_TOKEN = "INVOICE:BAIWANG:ACCESS_TOKEN";
    /** Redis 缓存键：百望 refresh_token */
    public static final String CACHE_KEY_REFRESH_TOKEN = "INVOICE:BAIWANG:REFRESH_TOKEN";
    /** Token 失效开放平台错误码 */
    private static final int ERROR_CODE_INVALID_TOKEN = 100002;
    /** HTTP 请求超时时间（毫秒） */
    private static final int HTTP_TIMEOUT_MS = 15000;
    /** refresh_token 默认缓存秒数（25 天，小于百望 30 天有效期） */
    private static final long REFRESH_TOKEN_TTL_SECONDS = 25L * 24 * 3600;
    /** access_token 默认缓存秒数（7 小时，小于百望 8 小时有效期） */
    private static final long DEFAULT_ACCESS_TOKEN_TTL_SECONDS = 7L * 3600;

    /** 缓存服务 */
    private final Cache<String> cache;

    /**
     * 获取有效的百望 access_token；优先读取缓存，缓存未命中时尝试 refresh_token 续期，失败则按账密重新登录。
     *
     * @param setting 百望电子发票系统设置
     * @return 有效的 access_token
     */
    public String getAccessToken(ElectronicInvoiceSetting setting) {
        if (cache != null) {
            String cachedToken = cache.getString(CACHE_KEY_ACCESS_TOKEN);
            if (CharSequenceUtil.isNotBlank(cachedToken)) {
                return cachedToken;
            }
            String cachedRefreshToken = cache.getString(CACHE_KEY_REFRESH_TOKEN);
            if (CharSequenceUtil.isNotBlank(cachedRefreshToken)) {
                try {
                    return refreshAccessToken(setting, cachedRefreshToken);
                } catch (RuntimeException e) {
                    log.warn("百望 refresh_token 刷新失败，将回退到账密重新登录: {}", e.getMessage());
                    clearTokenCache();
                }
            }
        }
        return loginForAccessToken(setting);
    }

    /**
     * 调用百望发票开具接口（baiwang.s.outputinvoice.invoice）提交蓝票开具申请。
     *
     * @param setting 百望电子发票系统设置
     * @param payload 开票业务报文对象
     * @return 百望返回的申请流水号 serialNo
     */
    public String issueInvoice(ElectronicInvoiceSetting setting, Map<String, Object> payload) {
        JSONObject result = executeBusinessRequest(setting, METHOD_INVOICE, payload);
        JSONObject response = result.getJSONObject("response");
        String serialNo = response == null ? null : response.getStr("serialNo");
        if (CharSequenceUtil.isBlank(serialNo)) {
            throw new ServiceException("百望开票接口未返回申请流水号");
        }
        return serialNo;
    }

    /**
     * 调用百望开票结果查询接口（baiwang.s.outputinvoice.query）查询单张发票状态与版式文件地址。
     *
     * @param setting  百望电子发票系统设置
     * @param serialNo 百望申请流水号（优先使用）
     * @param orderNo  开票单号（流水号为空时使用）
     * @return 查询到的发票结果；未查到记录时返回 null
     */
    public BaiwangInvoiceQueryResult queryInvoice(ElectronicInvoiceSetting setting, String serialNo, String orderNo) {
        Map<String, Object> payload = new LinkedHashMap<>();
        payload.put("taxNo", setting.getTaxNo());
        if (CharSequenceUtil.isNotBlank(serialNo)) {
            payload.put("serialNos", Collections.singletonList(serialNo));
        } else if (CharSequenceUtil.isNotBlank(orderNo)) {
            payload.put("orderNos", Collections.singletonList(orderNo));
        } else {
            throw new ServiceException("查询百望开票结果时，申请流水号和开票单号不能同时为空");
        }
        payload.put("detailMark", "0");

        JSONObject result = executeBusinessRequest(setting, METHOD_QUERY, payload);
        JSONArray list = result.getJSONArray("response");
        if (list == null || list.isEmpty()) {
            return null;
        }
        return list.getJSONObject(0).toBean(BaiwangInvoiceQueryResult.class);
    }

    /**
     * 调用百望开票失败重推接口（baiwang.s.outputinvoice.retry）重新推送失败的开票请求。
     *
     * @param setting  百望电子发票系统设置
     * @param serialNo 原申请流水号
     * @param orderNo  原开票单号
     * @return 重推后的申请流水号（若接口返回空则沿用原流水号）
     */
    public String retryInvoice(ElectronicInvoiceSetting setting, String serialNo, String orderNo) {
        Map<String, Object> payload = new LinkedHashMap<>();
        payload.put("taxNo", setting.getTaxNo());
        if (CharSequenceUtil.isNotBlank(serialNo)) {
            payload.put("serialNo", serialNo);
        }
        if (CharSequenceUtil.isNotBlank(orderNo)) {
            payload.put("orderNo", orderNo);
        }
        if (CharSequenceUtil.isNotBlank(setting.getInvoiceTerminalCode())) {
            payload.put("invoiceTerminalCode", setting.getInvoiceTerminalCode());
        }
        JSONObject result = executeBusinessRequest(setting, METHOD_RETRY, payload);
        JSONObject response = result.getJSONObject("response");
        String newSerialNo = response == null ? null : response.getStr("serialNo");
        return CharSequenceUtil.isNotBlank(newSerialNo) ? newSerialNo : serialNo;
    }

    /**
     * 调用百望快捷冲红接口（baiwang.s.outputinvoice.fastRed）发起全额冲红。
     *
     * @param setting 百望电子发票系统设置
     * @param payload 快捷冲红业务报文
     * @return 红票流水号与单号结果
     */
    public BaiwangFastRedResult fastRedInvoice(ElectronicInvoiceSetting setting, Map<String, Object> payload) {
        JSONObject result = executeBusinessRequest(setting, METHOD_FAST_RED, payload);
        JSONObject response = result.getJSONObject("response");
        if (response == null) {
            throw new ServiceException("百望快捷冲红接口未返回有效响应");
        }
        return response.toBean(BaiwangFastRedResult.class);
    }

    /**
     * 使用租户管理员账号和密码（MD5+SHA1 加密）向百望开放平台申请新的 access_token。
     *
     * @param setting 百望电子发票系统设置
     * @return 新获取的 access_token
     */
    private String loginForAccessToken(ElectronicInvoiceSetting setting) {
        Map<String, String> queryParams = new LinkedHashMap<>();
        queryParams.put("method", METHOD_OAUTH_TOKEN);
        queryParams.put("grant_type", "password");
        queryParams.put("version", API_VERSION);
        queryParams.put("client_id", setting.getAppKey());
        queryParams.put("timestamp", String.valueOf(System.currentTimeMillis()));

        Map<String, Object> body = new LinkedHashMap<>();
        body.put("username", setting.getUsername());
        body.put("password", BaiwangInvoiceSignUtil.encryptPassword(setting.getPassword(), setting.getUserSalt()));
        body.put("client_secret", setting.getAppSecret());

        JSONObject result = postJson(buildUrl(setting.getGatewayUrl(), queryParams), JSONUtil.toJsonStr(body));
        assertSuccess(result, METHOD_OAUTH_TOKEN);
        return cacheAndReturnToken(result.getJSONObject("response"));
    }

    /**
     * 使用 refresh_token 刷新百望 access_token。
     *
     * @param setting      百望电子发票系统设置
     * @param refreshToken 缓存的 refresh_token
     * @return 刷新后的 access_token
     */
    private String refreshAccessToken(ElectronicInvoiceSetting setting, String refreshToken) {
        Map<String, String> queryParams = new LinkedHashMap<>();
        queryParams.put("method", METHOD_OAUTH_TOKEN);
        queryParams.put("grant_type", "refresh_token");
        queryParams.put("refresh_token", refreshToken);
        queryParams.put("client_id", setting.getAppKey());
        queryParams.put("timestamp", String.valueOf(System.currentTimeMillis()));
        queryParams.put("version", API_VERSION);

        Map<String, Object> body = new LinkedHashMap<>();
        body.put("client_secret", setting.getAppSecret());

        JSONObject result = postJson(buildUrl(setting.getGatewayUrl(), queryParams), JSONUtil.toJsonStr(body));
        assertSuccess(result, METHOD_OAUTH_TOKEN);
        return cacheAndReturnToken(result.getJSONObject("response"));
    }

    /**
     * 缓存百望返回的 access_token 与 refresh_token，并返回 access_token。
     *
     * @param tokenResponse 百望 token 接口返回的 response 节点
     * @return access_token
     */
    private String cacheAndReturnToken(JSONObject tokenResponse) {
        if (tokenResponse == null || CharSequenceUtil.isBlank(tokenResponse.getStr("access_token"))) {
            throw new ServiceException("获取百望授权令牌失败：返回结果缺少 access_token");
        }
        String accessToken = tokenResponse.getStr("access_token");
        String refreshToken = tokenResponse.getStr("refresh_token");
        long expiresIn = tokenResponse.getLong("expires_in", DEFAULT_ACCESS_TOKEN_TTL_SECONDS);
        // 提前 5 分钟失效，防止临界点并发请求报 token 过期
        long accessTtl = Math.max(60L, Math.min(expiresIn - 300L, DEFAULT_ACCESS_TOKEN_TTL_SECONDS));
        if (cache != null) {
            cache.put(CACHE_KEY_ACCESS_TOKEN, accessToken, accessTtl);
            if (CharSequenceUtil.isNotBlank(refreshToken)) {
                cache.put(CACHE_KEY_REFRESH_TOKEN, refreshToken, REFRESH_TOKEN_TTL_SECONDS);
            }
        }
        return accessToken;
    }

    /**
     * 清除百望令牌缓存。
     */
    private void clearTokenCache() {
        if (cache != null) {
            cache.remove(CACHE_KEY_ACCESS_TOKEN);
            cache.remove(CACHE_KEY_REFRESH_TOKEN);
        }
    }

    /**
     * 执行带签名的百望业务接口调用；若遇到 token 失效错误码（100002），清理缓存后自动重登重试一次。
     *
     * @param setting 百望电子发票系统设置
     * @param method  百望接口方法名
     * @param payload 业务请求体
     * @return 解析后的完整响应 JSON
     */
    private JSONObject executeBusinessRequest(ElectronicInvoiceSetting setting, String method, Map<String, Object> payload) {
        String bodyJson = JSONUtil.toJsonStr(payload);
        String token = getAccessToken(setting);
        JSONObject result = doSignedPost(setting, method, token, bodyJson);
        if (!Boolean.TRUE.equals(result.getBool("success")) && isInvalidTokenError(result)) {
            log.warn("百望接口 {} 返回 token 失效，自动重新获取令牌并重试一次", method);
            clearTokenCache();
            String refreshedToken = loginForAccessToken(setting);
            result = doSignedPost(setting, method, refreshedToken, bodyJson);
        }
        assertSuccess(result, method);
        return result;
    }

    /**
     * 拼装公共参数、计算签名并发起 POST 请求。
     *
     * @param setting  百望电子发票系统设置
     * @param method   百望接口方法名
     * @param token    授权令牌
     * @param bodyJson 序列化后的业务 JSON
     * @return 解析后的响应 JSON
     */
    private JSONObject doSignedPost(ElectronicInvoiceSetting setting, String method, String token, String bodyJson) {
        TreeMap<String, String> params = new TreeMap<>();
        params.put("appKey", setting.getAppKey());
        params.put("format", FORMAT_JSON);
        params.put("method", method);
        params.put("requestId", UUID.randomUUID().toString());
        params.put("timestamp", String.valueOf(System.currentTimeMillis()));
        params.put("token", token);
        params.put("type", TYPE_SYNC);
        params.put("version", API_VERSION);

        String sign = BaiwangInvoiceSignUtil.signRequest(params, setting.getAppSecret(), bodyJson);
        Map<String, String> urlParams = new LinkedHashMap<>(params);
        urlParams.put("sign", sign);
        return postJson(buildUrl(setting.getGatewayUrl(), urlParams), bodyJson);
    }

    /**
     * 发送 HTTP POST JSON 请求并解析响应。
     *
     * @param url      完整请求地址
     * @param bodyJson 请求体 JSON
     * @return 响应 JSON 对象
     */
    private JSONObject postJson(String url, String bodyJson) {
        try (HttpResponse response = HttpRequest.post(url)
                .header("Content-Type", "application/json; charset=UTF-8")
                .body(bodyJson)
                .timeout(HTTP_TIMEOUT_MS)
                .execute()) {
            String responseBody = response.body();
            if (CharSequenceUtil.isBlank(responseBody)) {
                throw new ServiceException("百望开放平台返回空响应，HTTP状态码：" + response.getStatus());
            }
            return JSONUtil.parseObj(responseBody);
        } catch (ServiceException e) {
            throw e;
        } catch (RuntimeException e) {
            log.error("调用百望开放平台异常，url={}", url, e);
            throw new ServiceException("调用百望电子发票服务失败：" + e.getMessage());
        }
    }

    /**
     * 拼接网关地址与 URL 查询参数。
     *
     * @param gatewayUrl 网关基础地址
     * @param params     查询参数
     * @return 带编码查询参数的完整 URL
     */
    private String buildUrl(String gatewayUrl, Map<String, String> params) {
        StringBuilder sb = new StringBuilder(gatewayUrl);
        sb.append(gatewayUrl.contains("?") ? "&" : "?");
        boolean first = true;
        for (Map.Entry<String, String> entry : params.entrySet()) {
            if (!first) {
                sb.append("&");
            }
            first = false;
            sb.append(URLEncoder.encode(entry.getKey(), StandardCharsets.UTF_8))
                    .append("=")
                    .append(URLEncoder.encode(entry.getValue() == null ? "" : entry.getValue(), StandardCharsets.UTF_8));
        }
        return sb.toString();
    }

    /**
     * 判断响应是否为开放平台 token 失效错误。
     *
     * @param result 百望响应 JSON
     * @return 为 100002 错误时返回 true
     */
    private boolean isInvalidTokenError(JSONObject result) {
        JSONObject errorResponse = result.getJSONObject("errorResponse");
        return errorResponse != null && Integer.valueOf(ERROR_CODE_INVALID_TOKEN).equals(errorResponse.getInt("code"));
    }

    /**
     * 校验百望响应是否成功；失败时提取业务 subMessage 或平台 message 抛出 ServiceException。
     *
     * @param result 百望响应 JSON
     * @param method 接口名称
     */
    private void assertSuccess(JSONObject result, String method) {
        if (Boolean.TRUE.equals(result.getBool("success"))) {
            return;
        }
        JSONObject error = result.getJSONObject("errorResponse");
        String code = error == null ? "" : CharSequenceUtil.blankToDefault(error.getStr("subCode"), error.getStr("code"));
        String message = error == null ? "未知错误" : CharSequenceUtil.blankToDefault(error.getStr("subMessage"), error.getStr("message"));
        log.warn("百望接口调用失败，method={}, code={}, message={}", method, code, message);
        throw new ServiceException("百望电子发票调用失败" + (CharSequenceUtil.isNotBlank(code) ? "[" + code + "]" : "") + "：" + message);
    }
}
