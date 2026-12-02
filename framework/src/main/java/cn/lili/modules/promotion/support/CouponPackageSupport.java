package cn.lili.modules.promotion.support;

import cn.hutool.core.img.ImgUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.hutool.extra.qrcode.QrCodeUtil;
import cn.hutool.extra.qrcode.QrConfig;
import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.modules.promotion.entity.dos.CouponActivity;
import cn.lili.modules.promotion.entity.dos.CouponActivityItem;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.dos.MemberCouponSign;
import cn.lili.modules.promotion.entity.enums.CouponActivityTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.entity.vos.CouponActivityItemVO;
import cn.lili.modules.promotion.entity.vos.CouponPackageQrCodeVO;
import cn.lili.modules.promotion.entity.vos.CouponPackageVO;
import cn.lili.modules.promotion.service.CouponActivityItemService;
import cn.lili.modules.promotion.service.MemberCouponSignService;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.BaseSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wechat.util.WechatMpCodeUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Component;
import org.springframework.transaction.annotation.Transactional;

import javax.imageio.ImageIO;
import java.io.ByteArrayInputStream;
import java.math.BigDecimal;
import java.util.Base64;
import java.util.Date;
import java.util.List;

/**
 * 优惠券礼包详情查询、一键领取及推广二维码（H5 二维码 + 微信小程序葵花码）生成支撑组件。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Slf4j
@Component
@RequiredArgsConstructor
public class CouponPackageSupport {

    /** 优惠券活动关联项服务 */
    private final CouponActivityItemService couponActivityItemService;

    /** 会员优惠券领取标记服务 */
    private final MemberCouponSignService memberCouponSignService;

    /** 系统设置服务 */
    private final SettingService settingService;

    /** 微信小程序码生成工具 */
    private final WechatMpCodeUtil wechatMpCodeUtil;

    /** 优惠券活动发券支撑组件 */
    private final CouponActivityIssueSupport issueSupport;

    /**
     * 组装优惠券礼包详情，计算宣传总面额并结合当前登录买家判断是否已领取。
     *
     * @param couponActivity 已查询到的优惠券活动实体
     * @return 优惠券礼包详情展示对象
     */
    public CouponPackageVO getCouponPackageDetail(CouponActivity couponActivity) {
        if (couponActivity == null) {
            throw new ServiceException(ResultCode.PROMOTION_ACTIVITY_ERROR);
        }
        String couponActivityId = couponActivity.getId();
        CouponPackageVO couponPackageVO = new CouponPackageVO();
        couponPackageVO.setId(couponActivityId);
        couponPackageVO.setActivityName(couponActivity.getPromotionName());
        couponPackageVO.setStartTime(couponActivity.getStartTime());
        couponPackageVO.setEndTime(couponActivity.getEndTime());
        couponPackageVO.setPromotionStatus(couponActivity.getPromotionStatus());

        List<CouponActivityItemVO> itemList = couponActivityItemService.getCouponActivityItemListVO(couponActivityId);
        couponPackageVO.setCouponItems(itemList);

        BigDecimal totalAmount = BigDecimal.ZERO;
        if (itemList != null && !itemList.isEmpty()) {
            for (CouponActivityItemVO item : itemList) {
                if (item.getPrice() != null && item.getNum() != null) {
                    totalAmount = totalAmount.add(item.getPrice().multiply(BigDecimal.valueOf(item.getNum())));
                }
            }
        }
        couponPackageVO.setTotalAmount(totalAmount);

        boolean hasReceived = false;
        AuthUser currentUser = UserContext.getCurrentUser();
        if (currentUser != null) {
            LambdaQueryWrapper<MemberCouponSign> queryWrapper = new LambdaQueryWrapper<>();
            queryWrapper.eq(MemberCouponSign::getCouponActivityId, couponActivityId)
                    .eq(MemberCouponSign::getMemberId, currentUser.getId())
                    .gt(MemberCouponSign::getInvalidTime, new Date());
            hasReceived = memberCouponSignService.count(queryWrapper) > 0;
        }
        couponPackageVO.setHasReceived(hasReceived);
        return couponPackageVO;
    }

    /**
     * 买家一键领取优惠券礼包：校验活动时间与防重复领取标记，发券后写入本次活动期间的领取标记。
     *
     * @param couponActivity 已查询到的优惠券活动实体
     * @return 成功发放的会员优惠券列表
     */
    @Transactional(rollbackFor = Exception.class)
    public List<MemberCoupon> receiveCouponPackage(CouponActivity couponActivity) {
        AuthUser currentUser = UserContext.getCurrentUser();
        if (currentUser == null) {
            throw new ServiceException(ResultCode.USER_NOT_LOGIN);
        }
        if (couponActivity == null) {
            throw new ServiceException(ResultCode.PROMOTION_ACTIVITY_ERROR);
        }
        String couponActivityId = couponActivity.getId();
        if (!PromotionsStatusEnum.START.name().equals(couponActivity.getPromotionStatus())) {
            throw new ServiceException(ResultCode.PROMOTION_STATUS_END);
        }
        Date now = new Date();
        if (couponActivity.getStartTime() != null && couponActivity.getStartTime().after(now)) {
            throw new ServiceException(ResultCode.PROMOTION_START_TIME_ERROR);
        }
        if (couponActivity.getEndTime() != null && couponActivity.getEndTime().before(now)) {
            throw new ServiceException(ResultCode.PROMOTION_STATUS_END);
        }

        LambdaQueryWrapper<MemberCouponSign> signWrapper = new LambdaQueryWrapper<>();
        signWrapper.eq(MemberCouponSign::getCouponActivityId, couponActivityId)
                .eq(MemberCouponSign::getMemberId, currentUser.getId())
                .gt(MemberCouponSign::getInvalidTime, now);
        if (memberCouponSignService.count(signWrapper) > 0) {
            throw new ServiceException(ResultCode.COUPON_ACTIVITY_ITEM_ERROR);
        }

        List<CouponActivityItem> items = couponActivityItemService.getCouponActivityList(couponActivityId);
        if (items == null || items.isEmpty()) {
            throw new ServiceException(ResultCode.COUPON_NOT_EXIST);
        }

        List<MemberCoupon> memberCoupons = issueSupport.sendCoupon(currentUser, items);

        MemberCouponSign sign = new MemberCouponSign();
        sign.setMemberId(currentUser.getId());
        sign.setCouponActivityId(couponActivityId);
        sign.setInvalidTime(couponActivity.getEndTime() != null
                ? couponActivity.getEndTime() : new Date(now.getTime() + 86400000L * 30));
        memberCouponSignService.save(sign);
        return memberCoupons;
    }

    /**
     * 生成券礼包 H5 二维码及微信小程序葵花码；微信调用或图片解码失败时保留 H5 二维码并返回错误提示。
     *
     * @param couponActivityId 优惠券活动 ID
     * @param couponActivity   已查询到的优惠券活动实体
     * @param h5BaseUrl        H5 基础域名链接（可为空，空时回退读取基础设置）
     * @return 二维码与小程序码展示对象
     */
    public CouponPackageQrCodeVO getCouponPackageQrCode(String couponActivityId, CouponActivity couponActivity, String h5BaseUrl) {
        if (couponActivity == null || !CouponActivityTypeEnum.COUPON_PACKAGE.name().equals(couponActivity.getCouponActivityType())) {
            throw new ServiceException(ResultCode.PROMOTION_ACTIVITY_ERROR);
        }
        String resolvedBaseUrl = resolveH5BaseUrl(h5BaseUrl);
        String h5Url = resolvedBaseUrl + "/pages/promotion/coupon-pack?id=" + couponActivityId;
        // Hutool 已返回完整的图片 Data URI，不能再次拼接前缀，否则浏览器无法解码。
        String qrCodeBase64 = QrCodeUtil.generateAsBase64(h5Url, new QrConfig(300, 300), "png");

        CouponPackageQrCodeVO result = CouponPackageQrCodeVO.builder()
                .activityId(couponActivityId)
                .h5Url(h5Url)
                .qrCodeBase64(qrCodeBase64)
                .build();
        try {
            String code = wechatMpCodeUtil.createCode("pages/promotion/coupon-pack", "pack_" + couponActivityId);
            // 微信可能返回错误 JSON 的 Base64；确认是可读取图片后再转换为浏览器可用的 PNG Data URI。
            var image = ImageIO.read(new ByteArrayInputStream(Base64.getDecoder().decode(code)));
            if (image == null) {
                throw new ServiceException(ResultCode.WECHAT_QRCODE_ERROR);
            }
            result.setMiniProgramCodeBase64(ImgUtil.toBase64DataUri(image, "png"));
        } catch (Exception e) {
            log.warn("券礼包小程序码生成失败，活动ID：{}", couponActivityId);
            result.setMiniProgramCodeError("葵花码生成失败，请检查微信小程序配置及已发布的礼包页面后重试");
        }
        return result;
    }

    /**
     * 解析券礼包 H5 落地页基础域名，优先使用入参，其次读取系统基础设置，最后兜底本地默认地址。
     *
     * @param h5BaseUrl 外部传入的基础域名
     * @return 去除末尾斜杠的基础域名
     */
    private String resolveH5BaseUrl(String h5BaseUrl) {
        String baseUrl = h5BaseUrl;
        if (CharSequenceUtil.isEmpty(baseUrl)) {
            try {
                Setting setting = settingService.get(SettingEnum.BASE_SETTING.name());
                if (setting != null && CharSequenceUtil.isNotEmpty(setting.getSettingValue())) {
                    BaseSetting baseSetting = JSONUtil.toBean(setting.getSettingValue(), BaseSetting.class);
                    if (baseSetting != null && CharSequenceUtil.isNotEmpty(baseSetting.getStaticPageWapAddress())) {
                        baseUrl = baseSetting.getStaticPageWapAddress();
                    }
                }
            } catch (Exception e) {
                log.warn("获取基础设置H5域名失败，使用默认值", e);
            }
        }
        if (CharSequenceUtil.isEmpty(baseUrl)) {
            baseUrl = "http://localhost:8080";
        }
        if (baseUrl.endsWith("/")) {
            baseUrl = baseUrl.substring(0, baseUrl.length() - 1);
        }
        return baseUrl;
    }
}
