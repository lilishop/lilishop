package cn.lili.modules.promotion.serviceimpl;

import cn.hutool.core.date.DateUtil;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.promotion.entity.dos.BasePromotions;
import cn.lili.modules.promotion.entity.dos.Coupon;
import cn.lili.modules.promotion.entity.dos.PromotionGoods;
import cn.lili.modules.promotion.entity.dto.search.BasePromotionsSearchParams;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import cn.lili.modules.promotion.entity.enums.PromotionsStatusEnum;
import cn.lili.modules.promotion.service.AbstractPromotionsService;
import cn.lili.modules.promotion.service.PromotionGoodsService;
import cn.lili.modules.promotion.tools.PromotionTools;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.UpdateWrapper;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import org.springframework.transaction.annotation.Transactional;

import jakarta.validation.constraints.NotNull;
import java.util.*;

import static cn.lili.modules.promotion.tools.PromotionTools.queryPromotionStatus;

/**
 * 通用促销生命周期处理，复用促销商品服务维护绑定，不依赖延迟注入。
 *
 * @author paulG
 * @since 2021/11/30
 **/
public abstract class AbstractPromotionsServiceImpl<M extends BaseMapper<T>, T extends BasePromotions> implements AbstractPromotionsService<T> {

    /** 促销活动持久层 */
    protected final M baseMapper;

    /** 促销商品服务 */
    protected final PromotionGoodsService promotionGoodsService;

    /**
     * 构造通用促销服务基类。
     *
     * @param baseMapper            促销活动持久层
     * @param promotionGoodsService 促销商品服务
     */
    protected AbstractPromotionsServiceImpl(M baseMapper, PromotionGoodsService promotionGoodsService) {
        this.baseMapper = baseMapper;
        this.promotionGoodsService = promotionGoodsService;
    }

    @Override
    public T getById(String id) {
        return baseMapper.selectById(id);
    }

    @Override
    public List<T> list(Wrapper<T> queryWrapper) {
        return baseMapper.selectList(queryWrapper);
    }

    @Override
    public long count(Wrapper<T> queryWrapper) {
        Long total = baseMapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }

    @Override
    public boolean updateById(T entity) {
        return baseMapper.updateById(entity) > 0;
    }

    /**
     * 按条件更新促销活动，仅供子类内部复用，不向外部暴露通用 Wrapper 更新。
     *
     * @param updateWrapper 更新条件
     * @return 是否更新成功
     */
    protected boolean update(Wrapper<T> updateWrapper) {
        return baseMapper.update(null, updateWrapper) > 0;
    }

    @Override
    @Transactional(rollbackFor = {Exception.class})
    public boolean savePromotions(T promotions) {
        //过滤促销名称敏感词
        filterPromotionsSensitiveWords(promotions);
        this.initPromotion(promotions);
        this.checkPromotions(promotions);
        boolean save = baseMapper.insert(promotions) > 0;
        if (this.updatePromotionsGoods(promotions)) {
            this.updateGoodsIndex(promotions);
        }
        return save;
    }

    @Override
    @Transactional(rollbackFor = {Exception.class})
    public boolean updatePromotions(T promotions) {
        //过滤促销名称敏感词
        filterPromotionsSensitiveWords(promotions);
        this.checkStatus(promotions);
        this.checkPromotions(promotions);
        boolean save = saveOrUpdateEntity(promotions);
        if (this.updatePromotionsGoods(promotions)) {
            this.updateGoodsIndex(promotions);
        }
        return save;
    }

    /**
     * 过滤促销名称敏感词
     * 优惠券额外过滤优惠券名称
     *
     * @param promotions 促销信息
     */
    protected void filterPromotionsSensitiveWords(BasePromotions promotions) {
        promotions.setPromotionName(SensitiveWordsHelper.filter(SensitiveFilterScene.PROMOTION, promotions.getPromotionName()));
        if (promotions instanceof Coupon) {
            Coupon coupon = (Coupon) promotions;
            coupon.setCouponName(SensitiveWordsHelper.filter(SensitiveFilterScene.PROMOTION, coupon.getCouponName()));
        }
    }

    @Override
    @Transactional(rollbackFor = {Exception.class})
    public boolean updateStatus(List<String> ids, Long startTime, Long endTime) {
        List<T> promotionsList = this.list(new QueryWrapper<T>().in("id", ids));
        for (T t : promotionsList) {
            if (startTime != null && endTime != null) {
                t.setStartTime(new Date(startTime));
                t.setEndTime(new Date(endTime));
                this.checkPromotions(t);
            } else {
                t.setStartTime(null);
                t.setEndTime(null);
            }
            this.checkStatus(t);
            this.updatePromotionsGoods(t);
            this.updateGoodsIndex(t);
        }
        if (startTime != null && endTime != null) {
            return this.update(new UpdateWrapper<T>().in("id", ids).set("start_time", new Date(startTime)).set("end_time", new Date(endTime)));
        } else {
            return this.update(new UpdateWrapper<T>().in("id", ids).set("start_time", null).set("end_time", null));
        }
    }

    @Override
    @Transactional(rollbackFor = {Exception.class})
    public boolean removePromotions(List<String> ids) {
        for (String id : ids) {
            T promotions = this.getById(id);
            this.checkStatus(promotions);
            promotions.setStartTime(null);
            promotions.setEndTime(null);
            this.updateGoodsIndex(promotions);
        }
        this.promotionGoodsService.deletePromotionGoods(ids);
        return ids != null && !ids.isEmpty() && baseMapper.deleteBatchIds(ids) > 0;
    }

    @Override
    public <S extends BasePromotionsSearchParams> IPage<T> pageFindAll(S searchParams, PageVO page) {
        return baseMapper.selectPage(PageUtil.initPage(page), searchParams.queryWrapper());
    }

    @Override
    public <S extends BasePromotionsSearchParams> List<T> listFindAll(S searchParams) {
        return baseMapper.selectList(searchParams.queryWrapper());
    }

    /**
     * 初始化促销字段
     *
     * @param promotions 促销实体
     */
    @Override
    public void initPromotion(T promotions) {
        if (CharSequenceUtil.isEmpty(promotions.getScopeType())) {
            promotions.setScopeType(PromotionsScopeTypeEnum.PORTION_GOODS.name());
        }
    }

    /**
     * 检查促销参数
     *
     * @param promotions 促销实体
     */
    @Override
    public void checkPromotions(T promotions) {
        PromotionTools.checkPromotionTime(promotions.getStartTime(), promotions.getEndTime());
        if (!this.allowExistSame()) {
            this.checkSamePromotions(promotions);
        }
    }

    /**
     * 检查促销状态
     *
     * @param promotions 促销实体
     */
    @Override
    public void checkStatus(T promotions) {
        T byId = this.getById(promotions.getId());
        if (byId == null) {
            throw new ServiceException(ResultCode.PROMOTION_ACTIVITY_ERROR);
        }
    }

    /**
     * 更新促销商品信息
     *
     * @param promotions 促销实体
     * @return 是否更新成功
     */
    @Override
    @Transactional(rollbackFor = {Exception.class})
    public boolean updatePromotionsGoods(T promotions) {
        if (promotions.getStartTime() == null && promotions.getEndTime() == null) {
            this.promotionGoodsService.deletePromotionGoods(Collections.singletonList(promotions.getId()));
            return true;
        }
        boolean result = true;
        if (CharSequenceUtil.equalsAny(promotions.getScopeType(), PromotionsScopeTypeEnum.ALL.name(), PromotionsScopeTypeEnum.PORTION_GOODS_CATEGORY.name())) {
            PromotionGoods promotionGoods = new PromotionGoods();
            promotionGoods.setScopeId(promotions.getScopeId());
            promotionGoods.setScopeType(promotions.getScopeType());
            promotionGoods.setPromotionId(promotions.getId());
            promotionGoods.setStoreId(promotions.getStoreId());
            promotionGoods.setStoreName(promotions.getStoreName());
            promotionGoods.setStartTime(promotions.getStartTime());
            promotionGoods.setEndTime(promotions.getEndTime());
            promotionGoods.setPromotionType(this.getPromotionType().name());
            promotionGoods.setTitle(promotions.getPromotionName());
            this.promotionGoodsService.deletePromotionGoods(Collections.singletonList(promotions.getId()));
            result = this.promotionGoodsService.save(promotionGoods);
        }
        return result;
    }

    /**
     * 促销变更后处理，子类可覆盖实现额外逻辑
     */
    @Override
    @Transactional(rollbackFor = {Exception.class})
    public void updateGoodsIndex(T promotions) {
        // 默认无操作；促销信息在搜索时实时组装
    }

    @Override
    public boolean allowExistSame() {
        return false;
    }

    public void checkSamePromotions(T promotions) {
        if (promotions.getStartTime() == null || promotions.getEndTime() == null) {
            return;
        }

        // 遍历编辑活动开始时间的当天开始时间到结束的当天结束时间内的活动
        QueryWrapper<T> querySameWrapper = getSameWrapper(promotions);

        this.list(querySameWrapper).forEach(promotion -> {
            if (promotion.getStartTime() == null || promotion.getEndTime() == null) {
                return;
            }

            if (isOverlapping(promotions.getStartTime(), promotions.getEndTime(), promotion.getStartTime(), promotion.getEndTime())) {
                throw new ServiceException(ResultCode.PROMOTION_SAME_ACTIVE_EXIST);
            }

        });

    }

    /**
     * 获取相同时间段的促销活动
     *
     * @param promotions 促销活动
     * @return 相同时间段的促销活动
     * @param <T> 促销活动类型
     */
    private static <T extends BasePromotions> @NotNull QueryWrapper<T> getSameWrapper(T promotions) {
        QueryWrapper<T> querySameWrapper = new QueryWrapper<>();
        querySameWrapper.eq("store_id", promotions.getStoreId());
        querySameWrapper.eq("delete_flag", false);
        querySameWrapper.ne("id", promotions.getId());
        querySameWrapper.and(i -> i.or(queryPromotionStatus(PromotionsStatusEnum.NEW)).or(queryPromotionStatus(PromotionsStatusEnum.START)));
        querySameWrapper.and(i -> i.or(j -> j.between("start_time", DateUtil.beginOfDay(promotions.getStartTime()), DateUtil.endOfDay(promotions.getEndTime()))
                .or().between("end_time", DateUtil.beginOfDay(promotions.getStartTime()), DateUtil.endOfDay(promotions.getEndTime()))));
        return querySameWrapper;
    }

    /**
     * 判断两个时间段是否有交集
     *
     * @param a1 原时间段开始时间
     * @param a2 原时间段结束时间
     * @param b1 新时间段开始时间
     * @param b2 新时间段结束时间
     * @return 是否有交集
     */
    public static boolean isOverlapping(Date a1, Date a2, Date b1, Date b2) {
        // 两个时间段有交集的条件是：b1在a1和a2之间，或者b2在a1和a2之间，或者a1在b1和b2之间
        return (b1.before(a2) && b2.after(a1)) || (b1.before(a1) && b2.after(a2)) || (a1.before(b1) && a2.after(b2));
    }

    /**
     * 新增或按主键更新促销实体。
     *
     * @param promotions 促销实体
     * @return 是否写入成功
     */
    private boolean saveOrUpdateEntity(T promotions) {
        if (CharSequenceUtil.isBlank(promotions.getId()) || baseMapper.selectById(promotions.getId()) == null) {
            return baseMapper.insert(promotions) > 0;
        }
        return baseMapper.updateById(promotions) > 0;
    }

}
