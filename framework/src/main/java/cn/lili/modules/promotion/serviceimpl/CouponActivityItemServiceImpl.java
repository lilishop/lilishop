package cn.lili.modules.promotion.serviceimpl;

import cn.lili.modules.promotion.entity.dos.CouponActivityItem;
import cn.lili.modules.promotion.entity.vos.CouponActivityItemVO;
import cn.lili.modules.promotion.mapper.CouponActivityItemMapper;
import cn.lili.modules.promotion.service.CouponActivityItemService;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.Collection;
import java.util.List;

/**
 * 优惠券活动关联优惠券业务层实现
 *
 * @author Bulbasaur
 * @since 2021/5/21 6:42 下午
 */
@Service
@RequiredArgsConstructor
public class CouponActivityItemServiceImpl implements CouponActivityItemService {

    /** 优惠券活动关联项持久层 */
    private final CouponActivityItemMapper couponActivityItemMapper;

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean saveBatch(Collection<CouponActivityItem> entities) {
        if (entities == null || entities.isEmpty()) {
            return true;
        }
        for (CouponActivityItem entity : entities) {
            couponActivityItemMapper.insert(entity);
        }
        return true;
    }

    @Override
    public List<CouponActivityItem> getCouponActivityList(String activityId) {
        LambdaQueryWrapper<CouponActivityItem> lambdaQueryWrapper = new LambdaQueryWrapper<>();
        lambdaQueryWrapper.eq(CouponActivityItem::getActivityId, activityId);
        return couponActivityItemMapper.selectList(lambdaQueryWrapper);
    }

    @Override
    public List<CouponActivityItemVO> getCouponActivityItemListVO(String activityId) {
        return couponActivityItemMapper.getCouponActivityItemListVO(activityId);
    }

    @Override
    public void removeByCouponId(List<String> couponIds) {
        couponActivityItemMapper.delete(new LambdaQueryWrapper<CouponActivityItem>()
                .in(CouponActivityItem::getCouponId, couponIds));
    }
}
