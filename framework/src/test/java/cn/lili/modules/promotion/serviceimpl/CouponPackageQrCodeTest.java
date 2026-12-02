package cn.lili.modules.promotion.serviceimpl;

import cn.hutool.extra.qrcode.QrCodeUtil;
import cn.hutool.extra.qrcode.QrConfig;
import cn.lili.cache.Cache;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.promotion.entity.dos.CouponActivity;
import cn.lili.modules.promotion.entity.enums.CouponActivityTypeEnum;
import cn.lili.modules.promotion.entity.vos.CouponPackageQrCodeVO;
import cn.lili.modules.promotion.mapper.CouponActivityMapper;
import cn.lili.modules.promotion.service.CouponActivityItemService;
import cn.lili.modules.promotion.service.CouponService;
import cn.lili.modules.promotion.service.MemberCouponService;
import cn.lili.modules.promotion.service.MemberCouponSignService;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wechat.util.WechatMpCodeUtil;
import cn.lili.trigger.interfaces.TimeTrigger;
import org.junit.jupiter.api.Test;

import javax.imageio.ImageIO;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.util.Base64;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

/**
 * 券礼包推广码回归测试，验证图片可解码且扫码落地链接保留完整活动ID，不连接数据库。
 *
 * @author Bulbasaur
 * @since 2026-11-15
 */
class CouponPackageQrCodeTest {

    /**
     * 验证响应只有一份 Data URI 前缀，并实际解码 PNG 和二维码，避免仅检查字符串格式。
     *
     * @throws Exception 图片解码失败时抛出
     */
    @Test
    void generatesReadablePngForCouponPackageLandingPage() throws Exception {
        String activityId = "2121689012752809985";
        CouponActivityMapper mapper = mock(CouponActivityMapper.class);
        WechatMpCodeUtil wechat = mock(WechatMpCodeUtil.class);
        CouponActivityServiceImpl service = newService(mapper, wechat);
        CouponActivity activity = new CouponActivity();
        activity.setCouponActivityType(CouponActivityTypeEnum.COUPON_PACKAGE.name());
        when(mapper.selectById(activityId)).thenReturn(activity);
        String sample = QrCodeUtil.generateAsBase64("sample", new QrConfig(280, 280), "png");
        when(wechat.createCode("pages/promotion/coupon-pack", "pack_" + activityId))
                .thenReturn(sample.substring(sample.indexOf(',') + 1));

        CouponPackageQrCodeVO result = service.getCouponPackageQrCode(activityId, "https://m.example.com/");

        String expectedUrl = "https://m.example.com/pages/promotion/coupon-pack?id=" + activityId;
        assertThat(result.getActivityId()).isEqualTo(activityId);
        assertThat(result.getH5Url()).isEqualTo(expectedUrl);
        String prefix = "data:image/png;base64,";
        assertThat(result.getQrCodeBase64()).startsWith(prefix);
        byte[] png = Base64.getDecoder().decode(result.getQrCodeBase64().substring(prefix.length()));
        BufferedImage image = ImageIO.read(new ByteArrayInputStream(png));
        assertThat(image).isNotNull();
        assertThat(image.getWidth()).isEqualTo(300);
        assertThat(image.getHeight()).isEqualTo(300);
        assertThat(QrCodeUtil.decode(image)).isEqualTo(expectedUrl);
        verify(wechat).createCode("pages/promotion/coupon-pack", "pack_" + activityId);
        assertThat(result.getMiniProgramCodeError()).isNull();
        byte[] miniCode = Base64.getDecoder().decode(result.getMiniProgramCodeBase64().substring(prefix.length()));
        assertThat(ImageIO.read(new ByteArrayInputStream(miniCode))).isNotNull();
    }

    /** 微信返回错误JSON或抛出异常时，H5结果仍可用，且不把错误内容作为图片返回。 */
    @Test
    void keepsH5CodeWhenWechatFails() {
        CouponActivityMapper mapper = mock(CouponActivityMapper.class);
        WechatMpCodeUtil wechat = mock(WechatMpCodeUtil.class);
        CouponActivityServiceImpl service = newService(mapper, wechat);
        CouponActivity activity = new CouponActivity();
        activity.setCouponActivityType(CouponActivityTypeEnum.COUPON_PACKAGE.name());
        when(mapper.selectById("123")).thenReturn(activity);
        when(wechat.createCode("pages/promotion/coupon-pack", "pack_123"))
                .thenReturn(Base64.getEncoder().encodeToString("{\"errcode\":40001}".getBytes(java.nio.charset.StandardCharsets.UTF_8)))
                .thenThrow(new IllegalStateException("微信不可用"));
        for (int attempt = 0; attempt < 2; attempt++) {
            CouponPackageQrCodeVO result = service.getCouponPackageQrCode("123", "https://m.example.com");
            assertThat(result.getQrCodeBase64()).startsWith("data:image/png;base64,");
            assertThat(result.getMiniProgramCodeBase64()).isNull();
            assertThat(result.getMiniProgramCodeError()).isNotBlank();
        }
    }

    /** 只有券礼包才能生成礼包推广码，其他活动不得触发微信调用或短链接写入。 */
    @Test
    void rejectsNonPackageActivities() {
        CouponActivityMapper mapper = mock(CouponActivityMapper.class);
        WechatMpCodeUtil wechat = mock(WechatMpCodeUtil.class);
        CouponActivityServiceImpl service = newService(mapper, wechat);
        CouponActivity activity = new CouponActivity();
        activity.setCouponActivityType(CouponActivityTypeEnum.REGISTERED.name());
        when(mapper.selectById("123")).thenReturn(activity);
        assertThatThrownBy(() -> service.getCouponPackageQrCode("123", "https://m.example.com"))
                .isInstanceOf(ServiceException.class);
        verifyNoInteractions(wechat);
    }

    /**
     * 构造优惠券活动服务实例。
     *
     * @param mapper 优惠券活动持久层
     * @param wechat 微信小程序码生成工具
     * @return 优惠券活动服务
     */
    @SuppressWarnings("unchecked")
    private static CouponActivityServiceImpl newService(CouponActivityMapper mapper, WechatMpCodeUtil wechat) {
        cn.lili.modules.promotion.support.PromotionLifecycleSupport lifecycle =
                new cn.lili.modules.promotion.support.PromotionLifecycleSupport(mock(PromotionGoodsService.class));
        cn.lili.modules.promotion.support.CouponActivityIssueSupport issueSupport =
                new cn.lili.modules.promotion.support.CouponActivityIssueSupport(
                        mock(CouponService.class),
                        mock(MemberCouponService.class),
                        mock(CouponActivityItemService.class),
                        mock(MemberService.class),
                        mock(TimeTrigger.class),
                        mock(MessageTopicProperties.class));
        cn.lili.modules.promotion.support.CouponPackageSupport packageSupport =
                new cn.lili.modules.promotion.support.CouponPackageSupport(
                        mock(CouponActivityItemService.class),
                        mock(MemberCouponSignService.class),
                        mock(SettingService.class),
                        wechat,
                        issueSupport);
        return new CouponActivityServiceImpl(
                mapper,
                lifecycle,
                mock(CouponActivityItemService.class),
                mock(MemberCouponSignService.class),
                mock(Cache.class),
                issueSupport,
                packageSupport);
    }
}
