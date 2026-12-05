package cn.lili.common.utils;

import cn.lili.common.security.AuthUser;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.modules.payment.kit.plugin.wechat.WechatTransferSupport;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Jackson 3 公共 JSON 工具类契约单元测试，验证 AuthUser JWT 载荷、未知字段忽略、null 省略与微信下划线字段映射。
 *
 * @author Bulbasaur
 * @since 2026-12-05
 */
class JsonUtilTest {

    /**
     * 验证 AuthUser 序列化省略 null 字段，且反序列化能兼容额外未知字段。
     */
    @Test
    void roundTripsAuthUserAndIgnoresUnknownFields() {
        AuthUser user = new AuthUser();
        user.setId("u-1001");
        user.setUsername("alice");
        user.setRole(UserEnums.MEMBER);
        user.setIsSuper(false);

        String json = JsonUtil.toJson(user);
        assertNotNull(json);
        assertFalse(json.contains("storeId"));

        String legacyJsonWithExtra = "{\"id\":\"u-1001\",\"username\":\"alice\",\"role\":\"MEMBER\",\"isSuper\":false,\"unknownField\":\"ignored\"}";
        AuthUser parsed = JsonUtil.fromJson(legacyJsonWithExtra, AuthUser.class);
        assertNotNull(parsed);
        assertEquals("u-1001", parsed.getId());
        assertEquals("alice", parsed.getUsername());
        assertEquals(UserEnums.MEMBER, parsed.getRole());
        assertEquals(Boolean.FALSE, parsed.getIsSuper());
    }

    /**
     * 验证 null 与空白输入安全返回 null。
     */
    @Test
    void handlesNullAndBlankInputsSafely() {
        assertNull(JsonUtil.toJson(null));
        assertNull(JsonUtil.fromJson(null, AuthUser.class));
        assertNull(JsonUtil.fromJson("   ", AuthUser.class));
    }

    /**
     * 验证微信商家转账请求实体经 JsonUtil 序列化后仍严格输出微信 v3 所需的下划线字段名且省略空字段。
     */
    @Test
    void serializesWechatTransferRequestWithSnakeCaseKeys() {
        WechatTransferSupport.MerchantTransferWithAuthorizationRequest req =
                new WechatTransferSupport.MerchantTransferWithAuthorizationRequest();
        req.setAppid("wx123456");
        req.setOutBillNo("WD202612050001");
        req.setTransferSceneId("1000");
        req.setTransferAmount(100L);
        WechatTransferSupport.TransferSceneReportInfo info = new WechatTransferSupport.TransferSceneReportInfo();
        info.setInfoType("活动名称");
        info.setInfoContent("提现");
        req.setTransferSceneReportInfos(List.of(info));
        WechatTransferSupport.UserRecvStyle style = new WechatTransferSupport.UserRecvStyle();
        style.setType("CONFIRM_PAGE");
        req.setUserRecvStyle(style);

        String json = JsonUtil.toJson(req);
        assertTrue(json.contains("\"out_bill_no\":\"WD202612050001\""));
        assertTrue(json.contains("\"transfer_scene_id\":\"1000\""));
        assertTrue(json.contains("\"transfer_amount\":100"));
        assertTrue(json.contains("\"info_type\":\"活动名称\""));
        assertTrue(json.contains("\"user_recv_style\":{\"type\":\"CONFIRM_PAGE\"}"));
        assertFalse(json.contains("\"user_name\""));
    }
}
