package cn.lili.modules.live.util;

import cn.hutool.json.JSONObject;
import cn.hutool.json.JSONUtil;
import org.junit.jupiter.api.Test;

import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.zip.Inflater;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * 腾讯云直播 IM 服务端 UserSig 签发工具单元测试。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class GenerateUserSigTest {

    @Test
    void genTestUserSig_returnsEmptyWhenParamsMissingOrInvalid() {
        assertEquals("", GenerateUserSig.genTestUserSig("", "1400000000", "test-secret"));
        assertEquals("", GenerateUserSig.genTestUserSig("admin", "", "test-secret"));
        assertEquals("", GenerateUserSig.genTestUserSig("admin", "1400000000", ""));
        assertEquals("", GenerateUserSig.genTestUserSig("admin", "not-a-number", "test-secret"));
    }

    @Test
    void genTestUserSig_returnsValidCompressedTlsSignature() throws Exception {
        String sig = GenerateUserSig.genTestUserSig("admin", "1400000000", "unit-test-secret-key");
        assertNotNull(sig);
        assertFalse(sig.isEmpty());

        String stdBase64 = sig.replace('*', '+').replace('-', '/').replace('_', '=');
        byte[] compressed = Base64.getDecoder().decode(stdBase64);
        Inflater inflater = new Inflater();
        inflater.setInput(compressed);
        byte[] output = new byte[2048];
        int length = inflater.inflate(output);
        inflater.end();

        JSONObject doc = JSONUtil.parseObj(new String(output, 0, length, StandardCharsets.UTF_8));
        assertEquals("2.0", doc.getStr("TLS.ver"));
        assertEquals("admin", doc.getStr("TLS.identifier"));
        assertEquals(1400000000L, doc.getLong("TLS.sdkappid"));
        assertEquals(604800L, doc.getLong("TLS.expire"));
        assertFalse(doc.getStr("TLS.sig", "").isEmpty());
    }
}
