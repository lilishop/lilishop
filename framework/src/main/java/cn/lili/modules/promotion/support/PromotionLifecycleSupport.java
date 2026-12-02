package cn.lili.modules.promotion.support;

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
import jakarta.validation.constraints.NotNull;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Component;
import org.springframework.transaction.annotation.Transactional;

import java.util.Collections;
import java.util.Date;
import java.util.List;

import static cn.lili.modules.promotion.tools.PromotionTools.queryPromotionStatus;

/**
 * 通用促销生命周期支撑组件，以组合方式复用促销活动的增删改查、状态切换、敏感词过滤、重叠校验与促销商品同步逻辑。
 * 替代原有的抽象基类继承，避免各促销服务被迫手写父类透传构造器。
 *
 * @author Bulbasaur
 * @since 2026-12-02
 */
@Component
@RequiredArgsConstructor
public class PromotionLifecycleSupport {

    /** 促销商品服务 */
    private final PromotionGoodsService promotionGoodsService;

    /**
     * 按主键查询促销活动。
     *
     * @param mapper 促销活动持久层
     * @param id     促销活动主键
     * @param <T>    促销活动类型
     * @return 促销活动实体，不存在时返回 null
     */
    public <T extends BasePromotions> T getById(BaseMapper<T> mapper, String id) {
        return mapper.selectById(id);
    }

    /**
     * 按条件查询促销活动列表。
     *
     * @param mapper       促销活动持久层
     * @param queryWrapper 查询条件
     * @param <T>          促销活动类型
     * @return 促销活动列表
     */
    public <T extends BasePromotions> List<T> list(BaseMapper<T> mapper, Wrapper<T> queryWrapper) {
        return mapper.selectList(queryWrapper);
    }

    /**
     * 按条件统计促销活动数量。
     *
     * @param mapper       促销活动持久层
     * @param queryWrapper 查询条件
     * @param <T>          促销活动类型
     * @return 促销活动数量
     */
    public <T extends BasePromotions> long count(BaseMapper<T> mapper, Wrapper<T> queryWrapper) {
        Long total = mapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }

    /**
     * 按主键更新促销活动。
     *
     * @param mapper 促销活动持久层
     * @param entity 促销活动实体
     * @param <T>    促销活动类型
     * @return 是否更新成功
     */
    public <T extends BasePromotions> boolean updateById(BaseMapper<T> mapper, T entity) {
        return mapper.updateById(entity) > 0;
    }

    /**
     * 分页查询促销活动。
     *
     * @param mapper       促销活动持久层
     * @param searchParams 查询参数
     * @param page         分页参数
     * @param <T>          促销活动类型
     * @param <S>          促销查询参数类型
     * @return 分页结果
     */
    public <T extends BasePromotions, S extends BasePromotionsSearchParams> IPage<T> pageFindAll(
            BaseMapper<T> mapper, S searchParams, PageVO page) {
        return mapper.selectPage(PageUtil.initPage(page), searchParams.queryWrapper());
    }

    /**
     * 列表查询促销活动。
     *
     * @param mapper       促销活动持久层
     * @param searchParams 查询参数
     * @param <T>          促销活动类型
     * @param <S>          促销查询参数类型
     * @return 促销活动列表
     */
    public <T extends BasePromotions, S extends BasePromotionsSearchParams> List<T> listFindAll(
            BaseMapper<T> mapper, S searchParams) {
        return mapper.selectList(searchParams.queryWrapper());
    }

    /**
     * 通用促销保存流程：过滤敏感词、初始化、参数校验、落库、同步促销商品及变更后处理。
     *
     * @param mapper     促销活动持久层
     * @param service    当前促销服务（用于回调各活动自定义钩子）
     * @param promotions 促销实体
     * @param <T>        促销活动类型
     * @return 是否保存成功
     */
    @Transactional(rollbackFor = Exception.class)
    public <T extends BasePromotions> boolean savePromotions(
            BaseMapper<T> mapper, AbstractPromotionsService<T> service, T promotions) {
        filterPromotionsSensitiveWords(promotions);
        service.initPromotion(promotions);
        service.checkPromotions(promotions);
        boolean saved = mapper.insert(promotions) > 0;
        if (service.updatePromotionsGoods(promotions)) {
            service.updateGoodsIndex(promotions);
        }
        return saved;
    }

    /**
     * 通用促销更新流程：过滤敏感词、状态校验、参数校验、落库、同步促销商品及变更后处理。
     *
     * @param mapper     促销活动持久层
     * @param service    当前促销服务（用于回调各活动自定义钩子）
     * @param promotions 促销实体
     * @param <T>        促销活动类型
     * @return 是否更新成功
     */
    @Transactional(rollbackFor = Exception.class)
    public <T extends BasePromotions> boolean updatePromotions(
            BaseMapper<T> mapper, AbstractPromotionsService<T> service, T promotions) {
        filterPromotionsSensitiveWords(promotions);
        service.checkStatus(promotions);
        service.checkPromotions(promotions);
        boolean saved = saveOrUpdateEntity(mapper, promotions);
        if (service.updatePromotionsGoods(promotions)) {
            service.updateGoodsIndex(promotions);
        }
        return saved;
    }

    /**
     * 批量更新促销活动时间与启停状态；当开始和结束时间均为空时视为关闭活动。
     *
     * @param mapper    促销活动持久层
     * @param service   当前促销服务
     * @param ids       促销活动主键集合
     * @param startTime 开始时间戳（毫秒），为空表示关闭
     * @param endTime   结束时间戳（毫秒），为空表示关闭
     * @param <T>       促销活动类型
     * @return 是否更新成功
     */
    @Transactional(rollbackFor = Exception.class)
    public <T extends BasePromotions> boolean updateStatus(
            BaseMapper<T> mapper, AbstractPromotionsService<T> service, List<String> ids, Long startTime, Long endTime) {
        List<T> promotionsList = service.list(new QueryWrapper<T>().in("id", ids));
        for (T promotion : promotionsList) {
            if (startTime != null && endTime != null) {
                promotion.setStartTime(new Date(startTime));
                promotion.setEndTime(new Date(endTime));
                service.checkPromotions(promotion);
            } else {
                promotion.setStartTime(null);
                promotion.setEndTime(null);
            }
            service.checkStatus(promotion);
            service.updatePromotionsGoods(promotion);
            service.updateGoodsIndex(promotion);
        }
        if (startTime != null && endTime != null) {
            return mapper.update(null, new UpdateWrapper<T>().in("id", ids)
                    .set("start_time", new Date(startTime))
                    .set("end_time", new Date(endTime))) > 0;
        }
        return mapper.update(null, new UpdateWrapper<T>().in("id", ids)
                .set("start_time", null)
                .set("end_time", null)) > 0;
    }

    /**
     * 批量删除促销活动及其促销商品绑定记录。
     *
     * @param mapper  促销活动持久层
     * @param service 当前促销服务
     * @param ids     促销活动主键集合
     * @param <T>     促销活动类型
     * @return 是否删除成功
     */
    @Transactional(rollbackFor = Exception.class)
    public <T extends BasePromotions> boolean removePromotions(
            BaseMapper<T> mapper, AbstractPromotionsService<T> service, List<String> ids) {
        for (String id : ids) {
            T promotions = service.getById(id);
            service.checkStatus(promotions);
            promotions.setStartTime(null);
            promotions.setEndTime(null);
            service.updateGoodsIndex(promotions);
        }
        promotionGoodsService.deletePromotionGoods(ids);
        return ids != null && !ids.isEmpty() && mapper.deleteBatchIds(ids) > 0;
    }

    /**
     * 过滤促销名称敏感词；优惠券实体额外过滤优惠券名称。
     *
     * @param promotions 促销实体
     */
    public void filterPromotionsSensitiveWords(BasePromotions promotions) {
        promotions.setPromotionName(SensitiveWordsHelper.filter(SensitiveFilterScene.PROMOTION, promotions.getPromotionName()));
        if (promotions instanceof Coupon coupon) {
            coupon.setCouponName(SensitiveWordsHelper.filter(SensitiveFilterScene.PROMOTION, coupon.getCouponName()));
        }
    }

    /**
     * 执行通用促销时间与同店重叠校验。
     *
     * @param service    当前促销服务
     * @param promotions 促销实体
     * @param <T>        促销活动类型
     */
    public <T extends BasePromotions> void checkPromotions(AbstractPromotionsService<T> service, T promotions) {
        PromotionTools.checkPromotionTime(promotions.getStartTime(), promotions.getEndTime());
        if (!service.allowExistSame()) {
            checkSamePromotions(service, promotions);
        }
    }

    /**
     * 校验促销活动是否存在。
     *
     * @param service    当前促销服务
     * @param promotions 促销实体
     * @param <T>        促销活动类型
     */
    public <T extends BasePromotions> void checkStatus(AbstractPromotionsService<T> service, T promotions) {
        T byId = service.getById(promotions.getId());
        if (byId == null) {
            throw new ServiceException(ResultCode.PROMOTION_ACTIVITY_ERROR);
        }
    }

    /**
     * 同步全品类或指定分类促销对应的促销商品记录；关闭活动时清空关联促销商品。
     *
     * @param service    当前促销服务
     * @param promotions 促销实体
     * @param <T>        促销活动类型
     * @return 是否同步成功
     */
    @Transactional(rollbackFor = Exception.class)
    public <T extends BasePromotions> boolean updatePromotionsGoods(AbstractPromotionsService<T> service, T promotions) {
        if (promotions.getStartTime() == null && promotions.getEndTime() == null) {
            promotionGoodsService.deletePromotionGoods(Collections.singletonList(promotions.getId()));
            return true;
        }
        boolean result = true;
        if (CharSequenceUtil.equalsAny(promotions.getScopeType(),
                PromotionsScopeTypeEnum.ALL.name(), PromotionsScopeTypeEnum.PORTION_GOODS_CATEGORY.name())) {
            PromotionGoods promotionGoods = new PromotionGoods();
            promotionGoods.setScopeId(promotions.getScopeId());
            promotionGoods.setScopeType(promotions.getScopeType());
            promotionGoods.setPromotionId(promotions.getId());
            promotionGoods.setStoreId(promotions.getStoreId());
            promotionGoods.setStoreName(promotions.getStoreName());
            promotionGoods.setStartTime(promotions.getStartTime());
            promotionGoods.setEndTime(promotions.getEndTime());
            promotionGoods.setPromotionType(service.getPromotionType().name());
            promotionGoods.setTitle(promotions.getPromotionName());
            promotionGoodsService.deletePromotionGoods(Collections.singletonList(promotions.getId()));
            result = promotionGoodsService.save(promotionGoods);
        }
        return result;
    }

    /**
     * 检查同店铺下是否存在时间重叠的同类活动。
     *
     * @param service    当前促销服务
     * @param promotions 待校验促销实体
     * @param <T>        促销活动类型
     */
    public <T extends BasePromotions> void checkSamePromotions(AbstractPromotionsService<T> service, T promotions) {
        if (promotions.getStartTime() == null || promotions.getEndTime() == null) {
            return;
        }
        QueryWrapper<T> querySameWrapper = getSameWrapper(promotions);
        service.list(querySameWrapper).forEach(promotion -> {
            if (promotion.getStartTime() == null || promotion.getEndTime() == null) {
                return;
            }
            if (isOverlapping(promotions.getStartTime(), promotions.getEndTime(), promotion.getStartTime(), promotion.getEndTime())) {
                throw new ServiceException(ResultCode.PROMOTION_SAME_ACTIVE_EXIST);
            }
        });
    }

    /**
     * 判断两个时间段是否存在交集。
     *
     * @param a1 原时间段开始时间
     * @param a2 原时间段结束时间
     * @param b1 新时间段开始时间
     * @param b2 新时间段结束时间
     * @return 存在交集返回 true
     */
    public static boolean isOverlapping(Date a1, Date a2, Date b1, Date b2) {
        return (b1.before(a2) && b2.after(a1)) || (b1.before(a1) && b2.after(a2)) || (a1.before(b1) && a2.after(b2));
    }

    /**
     * 构造同店铺同类活动时间重叠查询条件。
     *
     * @param promotions 促销活动
     * @param <T>        促销活动类型
     * @return 查询条件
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
     * 新增或按主键更新促销实体。
     *
     * @param mapper     促销活动持久层
     * @param promotions 促销实体
     * @param <T>        促销活动类型
     * @return 是否写入成功
     */
    private <T extends BasePromotions> boolean saveOrUpdateEntity(BaseMapper<T> mapper, T promotions) {
        if (CharSequenceUtil.isBlank(promotions.getId()) || mapper.selectById(promotions.getId()) == null) {
            return mapper.insert(promotions) > 0;
        }
        return mapper.updateById(promotions) > 0;
    }
}
