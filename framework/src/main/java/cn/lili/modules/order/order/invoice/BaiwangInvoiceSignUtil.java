package cn.lili.modules.order.order.invoice;

import cn.hutool.crypto.digest.DigestUtil;

import java.util.Map;
import java.util.TreeMap;

/**
 * 百望云开放平台 POST 协议加密与签名工具类。
 * 负责登录密码加密（MD5 小写后再 SHA-1）以及业务接口公共参数 + 请求体 MD5 大写签名。
 *
 * @author Bulbasaur
 * @since 2026-12-03
 */
public final class BaiwangInvoiceSignUtil {

    private BaiwangInvoiceSignUtil() {
    }

    /**
     * 按百望开放平台规则加密登录密码：先对「明文密码 + 用户盐值」做 32 位小写 MD5，再对结果做 SHA-1 加密。
     *
     * @param plainPassword 明文密码
     * @param userSalt      用户盐值
     * @return 加密后的密码密文（40 位小写十六进制）
     */
    public static String encryptPassword(String plainPassword, String userSalt) {
        String md5Lower = DigestUtil.md5Hex((plainPassword == null ? "" : plainPassword)
                + (userSalt == null ? "" : userSalt));
        return DigestUtil.sha1Hex(md5Lower);
    }

    /**
     * 生成百望业务接口请求签名：
     * 1. 将除 sign 外的所有公共参数按参数名 ASCII 升序排列并拼接为 key1value1key2value2；
     * 2. 拼接为 appSecret + 排序参数串 + 请求体 JSON + appSecret；
     * 3. 计算 32 位十六进制大写 MD5。
     *
     * @param publicParams 公共请求参数（不含 sign）
     * @param appSecret    开发者密钥 appSecret
     * @param requestBody  序列化后的请求体 JSON（必须与实际发送的 HTTP Body 完全一致）
     * @return 32 位大写十六进制签名值
     */
    public static String signRequest(Map<String, String> publicParams, String appSecret, String requestBody) {
        TreeMap<String, String> sorted = new TreeMap<>();
        if (publicParams != null) {
            for (Map.Entry<String, String> entry : publicParams.entrySet()) {
                if (entry.getKey() == null || "sign".equals(entry.getKey()) || entry.getValue() == null) {
                    continue;
                }
                sorted.put(entry.getKey(), entry.getValue());
            }
        }
        StringBuilder signSource = new StringBuilder();
        signSource.append(appSecret == null ? "" : appSecret);
        for (Map.Entry<String, String> entry : sorted.entrySet()) {
            signSource.append(entry.getKey()).append(entry.getValue());
        }
        signSource.append(requestBody == null ? "" : requestBody);
        signSource.append(appSecret == null ? "" : appSecret);
        return DigestUtil.md5Hex(signSource.toString()).toUpperCase();
    }
}
