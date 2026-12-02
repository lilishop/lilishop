package cn.lili.modules.promotion.service;

import cn.lili.modules.promotion.entity.dos.MemberCouponSign;
import cn.lili.modules.promotion.entity.vos.CouponActivityVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;

import java.util.List;

/**
 * 优惠券领取标记业务层
 *
 * @author liushuai(liushuai711 @ gmail.com)
 * @version v4.0
 * @Description:
 * @since 2023/1/3 18:12
 */
public interface MemberCouponSignService {

    /**
     * 保存会员优惠券领取标记。
     *
     * @param entity 领取标记实体
     * @return 是否保存成功
     */
    boolean save(MemberCouponSign entity);

    /**
     * 按条件统计会员优惠券领取标记数量。
     *
     * @param queryWrapper 查询条件
     * @return 符合条件的记录数
     */
    long count(Wrapper<MemberCouponSign> queryWrapper);

    /**
     * 清除失效标记
     */
    void clean();

    /**
     * 过滤并返回本次可领取的优惠券活动列表，同时写入领取标记
     *
     * @param couponActivity 待过滤优惠券活动列表
     * @return 本次生效可领取的活动列表
     */
    List<CouponActivityVO> receiveCoupon(List<CouponActivityVO> couponActivity);
}