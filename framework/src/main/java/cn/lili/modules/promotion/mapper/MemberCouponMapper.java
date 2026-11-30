package cn.lili.modules.promotion.mapper;

import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import cn.lili.modules.promotion.entity.vos.MemberCouponVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;
import com.baomidou.mybatisplus.core.toolkit.Constants;
import com.baomidou.mybatisplus.extension.plugins.pagination.Page;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Select;

import java.util.List;

/**
 * 客户优惠券数据处理层
 *
 * @author Chopper
 * @since 2020/8/21
 */
public interface MemberCouponMapper extends BaseMapper<MemberCoupon> {

    /**
     * 读取同客户同券的当前领取记录；配合券模板锁防止重复读快照绕过每人限领数。
     *
     * @param couponId 优惠券模板ID
     * @param memberId 客户ID
     * @return 已领取会员券ID列表（沿用原限领规则，包含历史状态）
     */
    @Select("SELECT id FROM li_member_coupon WHERE coupon_id = #{couponId} AND member_id = #{memberId} AND delete_flag = 0 FOR UPDATE")
    List<String> lockReceivedIds(@Param("couponId") String couponId, @Param("memberId") String memberId);

    @Select("SELECT mc.*,c.coupon_name FROM li_member_coupon mc LEFT JOIN li_coupon c ON mc.coupon_id = c.id ${ew.customSqlSegment}")
    Page<MemberCouponVO> getMemberCoupons(Page<MemberCoupon> page, @Param(Constants.WRAPPER) Wrapper<MemberCouponVO> queryWrapper);

}
