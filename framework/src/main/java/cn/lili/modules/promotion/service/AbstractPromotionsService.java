package cn.lili.modules.promotion.service;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.PromotionTypeEnum;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.promotion.entity.dos.BasePromotions;
import cn.lili.modules.promotion.entity.dto.search.BasePromotionsSearchParams;
import cn.lili.modules.promotion.entity.enums.PromotionsScopeTypeEnum;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.List;

/**
 * 抽象通用促销服务
 * 如需拓展原促销实体字段，新拓展类继承自促销实体即可
 *
 * @param <T> 促销类型，继承自促销基础类
 * @author paulG
 * @since 2021/11/18
 **/
public interface AbstractPromotionsService<T extends BasePromotions> {

    /**
     * 根据 ID 查询促销活动。
     *
     * @param id 促销活动 ID
     * @return 促销活动实体，不存在时返回 null
     */
    T getById(String id);

    /**
     * 按条件查询促销活动列表。
     *
     * @param queryWrapper 查询条件
     * @return 促销活动列表
     */
    List<T> list(Wrapper<T> queryWrapper);

    /**
     * 按条件统计促销活动数量。
     *
     * @param queryWrapper 查询条件
     * @return 促销活动数量
     */
    long count(Wrapper<T> queryWrapper);

    /**
     * 根据 ID 更新促销活动。
     *
     * @param entity 促销活动实体
     * @return 是否更新成功
     */
    boolean updateById(T entity);

    /**
     * 通用促销保存
     * 调用顺序:
     * 1. initPromotion 初始化促销信息
     * 2. checkPromotions 检查促销参数
     * 3. save 保存促销信息
     * 4. updatePromotionGoods 更新促销商品信息
     * 5. updateGoodsIndex 促销变更后处理（子类可覆盖）
     *
     * @param promotions 促销信息
     * @return 是否保存成功
     */
    boolean savePromotions(T promotions);

    /**
     * 通用促销更新
     * 调用顺序:
     * 1. checkStatus 检查促销状态
     * 2. checkPromotions 检查促销参数
     * 3. saveOrUpdate 保存促销信息
     * 4. updatePromotionGoods 更新促销商品信息
     * 5. updateGoodsIndex 促销变更后处理（子类可覆盖）
     *
     * @param promotions 促销信息
     * @return 是否更新成功
     */
    boolean updatePromotions(T promotions);

    /**
     * 更新促销状态
     * 如果要更新促销状态为关闭，startTime和endTime置为空即可
     *
     * @param ids       促销id集合
     * @param startTime 开始时间
     * @param endTime   结束时间
     * @return 是否更新成功
     */
    boolean updateStatus(List<String> ids, Long startTime, Long endTime);

    /**
     * 移除促销活动
     *
     * @param ids 促销活动id集合
     * @return 是否移除成功
     */
    boolean removePromotions(List<String> ids);

    /**
     * 分页查询促销信息
     *
     * @param searchParams 查询参数，继承自继承促销查询参数
     * @param page         分页参数
     * @param <S>          继承自基础促销查询参数的促销查询参数
     * @return 分页促销信息
     */
    <S extends BasePromotionsSearchParams> IPage<T> pageFindAll(S searchParams, PageVO page);

    /**
     * 列表查询促销信息
     *
     * @param searchParams 查询参数，继承自继承促销查询参数
     * @param <S> 继承自基础促销查询参数的促销查询参数
     * @return 列表促销信息
     */
    <S extends BasePromotionsSearchParams> List<T> listFindAll(S searchParams);

    /**
     * 初始化促销字段
     *
     * @param promotions 促销实体
     */
    default void initPromotion(T promotions) {
        if (CharSequenceUtil.isEmpty(promotions.getScopeType())) {
            promotions.setScopeType(PromotionsScopeTypeEnum.PORTION_GOODS.name());
        }
    }

    /**
     * 检查促销参数
     *
     * @param promotions 促销实体
     */
    void checkPromotions(T promotions);

    /**
     * 检查促销状态
     *
     * @param promotions 促销实体
     */
    void checkStatus(T promotions);

    /**
     * 更新促销商品信息
     *
     * @param promotions 促销实体
     * @return 是否更新成功
     */
    boolean updatePromotionsGoods(T promotions);

    /**
     * 促销变更后处理，子类可覆盖实现额外逻辑
     *
     * @param promotions 促销实体
     */
    default void updateGoodsIndex(T promotions) {
        // 默认无操作；促销信息在搜索时实时组装
    }

    /**
     * 当前促销类型
     *
     * @return 当前促销类型
     */
    PromotionTypeEnum getPromotionType();

    /**
     * 是否允许同一时间内存在相同的促销
     *
     * @return 是否允许同一时间内存在相同的促销
     */
    default boolean allowExistSame() {
        return false;
    }

}
