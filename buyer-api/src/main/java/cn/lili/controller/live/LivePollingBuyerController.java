package cn.lili.controller.live;

import cn.lili.common.enums.ResultUtil;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.vo.ResultMessage;
import cn.lili.modules.live.entity.vos.LivePollingDataVO;
import cn.lili.modules.live.service.LivePollingDataCacheService;
import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.dto.search.MemberCouponSearchParams;
import cn.lili.modules.promotion.service.MemberCouponService;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.Collections;
import java.util.List;

/**
 * 买家端直播轮询聚合接口
 *
 * @author chc
 * @since 2022/6/21 14:46
 */
@RestController
@Tag(name = "直播流接口")
@RequestMapping("/buyer/live/room/polling")
@RequiredArgsConstructor
public class LivePollingBuyerController {

    /** 直播轮询公共数据缓存服务 */
    private final LivePollingDataCacheService livePollingDataCacheService;

    /** 会员优惠券服务 */
    private final MemberCouponService memberCouponService;

    @Operation(summary = "获取直播轮询聚合数据")
    @GetMapping("/{id}")
    public ResultMessage<LivePollingDataVO> pollingData(@PathVariable("id") String id) {
        // 先读取公共缓存数据（无用户维度），显著降低高并发时的数据库压力。
        LivePollingDataVO globalData = livePollingDataCacheService.getGlobalPollingData(id);
        if (globalData == null) {
            globalData = new LivePollingDataVO();
        }

        List<MemberCoupon> liveCouponReceives = Collections.emptyList();
        AuthUser currentUser = UserContext.getCurrentUser();
        // 仅在直播间存在有效直播券时才查询当前用户的领券记录，避免无券直播间的高频轮询穿透数据库。
        if (currentUser != null && globalData.getLiveCoupon() != null) {
            MemberCouponSearchParams param = new MemberCouponSearchParams();
            param.setMemberId(currentUser.getId());
            param.setLiveRoomId(id);
            liveCouponReceives = memberCouponService.getMemberCoupons(param);
        }

        // 构造响应副本，避免把用户维度数据写回缓存对象。
        LivePollingDataVO response = LivePollingDataVO.builder()
                .liveDetail(globalData.getLiveDetail())
                .goodsList(globalData.getGoodsList())
                .liveCoupon(globalData.getLiveCoupon())
                .liveCouponReceives(liveCouponReceives)
                .build();
        return ResultUtil.data(response);
    }
}
