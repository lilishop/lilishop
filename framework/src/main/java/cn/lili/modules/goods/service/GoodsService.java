package cn.lili.modules.goods.service;

import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dto.GoodsOperationDTO;
import cn.lili.modules.goods.entity.dto.GoodsSearchParams;
import cn.lili.modules.goods.entity.enums.GoodsAuthEnum;
import cn.lili.modules.goods.entity.enums.GoodsStatusEnum;
import cn.lili.modules.goods.entity.vos.GoodsNumVO;
import cn.lili.modules.goods.entity.vos.GoodsVO;
import cn.lili.modules.store.entity.dos.Store;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;
import java.util.List;

/**
 * 商品业务层
 *
 * @author pikachu
 * @since 2020-02-23 16:18:56
 */
public interface GoodsService {

    /**
     * 根据ID查询商品
     *
     * @param id 商品ID
     * @return 商品信息
     */
    Goods getById(String id);

    /**
     * 根据ID集合批量查询商品
     *
     * @param ids 商品ID集合
     * @return 商品列表
     */
    List<Goods> listByIds(Collection<String> ids);

    /**
     * 根据商品ID和店铺ID查询商品
     *
     * @param id      商品ID
     * @param storeId 店铺ID
     * @return 商品信息
     */
    Goods getByIdAndStoreId(String id, String storeId);

    /**
     * 根据品牌获取商品
     *
     * @param brandIds 品牌ids
     * @return 商品列表
     */
    List<Goods> getByBrandIds(List<String> brandIds);

    /**
     * 下架所有商家商品
     *
     * @param storeId 店铺ID
     */
    void underStoreGoods(String storeId);

    /**
     * 获取某分类下的商品数量
     *
     * @param categoryId 分类ID
     * @return 商品数量
     */
    long getGoodsCountByCategory(String categoryId);

    /**
     * 添加商品。
     * <p>
     * {@code goodsParamsDTOList} 三态：非空数组写入该 JSON 并重建倒排；空数组 {@code []} 写入 {@code "[]"} 并清空倒排；
     * {@code null} 不写 params、不碰倒排。
     *
     * @param goodsOperationDTO 商品操作参数
     * @return 新商品ID
     */
    String addGoods(GoodsOperationDTO goodsOperationDTO);

    /**
     * 修改商品。
     * <p>
     * {@code goodsParamsDTOList} 三态：非空数组写入该 JSON 并重建倒排；空数组 {@code []} 写入 {@code "[]"} 并清空倒排；
     * {@code null} 表示本次不更新参数（{@code li_goods.params} 与倒排表均保持原值）。
     *
     * @param goodsOperationDTO 商品操作参数
     * @param goodsId           商品ID
     */
    void editGoods(GoodsOperationDTO goodsOperationDTO, String goodsId);

    /**
     * 查询商品VO
     *
     * @param goodsId 商品id
     * @return 商品VO，商品不存在时返回null，由调用方决定如何处理
     */
    GoodsVO getGoodsVO(String goodsId);

    /**
     * 商品查询
     *
     * @param goodsSearchParams 查询参数
     * @return 商品分页
     */
    IPage<Goods> queryByParams(GoodsSearchParams goodsSearchParams);

    /**
     * 获取商品数量
     *
     * @param goodsSearchParams 查询参数
     * @return 商品数量
     */
    GoodsNumVO getGoodsNumVO(GoodsSearchParams goodsSearchParams);

    /**
     * 商品查询
     *
     * @param goodsSearchParams 查询参数
     * @return 商品信息
     */
    List<Goods> queryListByParams(GoodsSearchParams goodsSearchParams);

    /**
     * 批量审核商品
     *
     * @param goodsIds      商品id列表
     * @param goodsAuthEnum 审核操作
     * @return 审核结果
     */
    boolean auditGoods(List<String> goodsIds, GoodsAuthEnum goodsAuthEnum);

    /**
     * 更新商品上架状态
     *
     * @param goodsIds        商品ID集合
     * @param goodsStatusEnum 更新的商品状态
     * @param underReason     下架原因
     * @return 更新结果
     */
    Boolean updateGoodsMarketAble(List<String> goodsIds, GoodsStatusEnum goodsStatusEnum, String underReason);

    /**
     * 按店铺更新商品上架状态
     *
     * @param storeId         店铺ID
     * @param goodsStatusEnum 更新的商品状态
     * @param underReason     下架原因
     * @return 更新结果
     */
    Boolean updateGoodsMarketAbleByStoreId(String storeId, GoodsStatusEnum goodsStatusEnum, String underReason);

    /**
     * 管理端更新商品上架状态
     *
     * @param goodsIds        商品ID集合
     * @param goodsStatusEnum 更新的商品状态
     * @param underReason     下架原因
     * @return 更新结果
     */
    Boolean managerUpdateGoodsMarketAble(List<String> goodsIds, GoodsStatusEnum goodsStatusEnum, String underReason);

    /**
     * 删除商品
     *
     * @param goodsIds 商品ID
     * @return 操作结果
     */
    Boolean deleteGoods(List<String> goodsIds);

    /**
     * 设置商品运费模板
     *
     * @param goodsIds   商品列表
     * @param templateId 运费模板ID
     * @return 操作结果
     */
    Boolean freight(List<String> goodsIds, String templateId);

    /**
     * 修改商品库存数量
     *
     * @param goodsId 商品ID
     */
    void updateStock(String goodsId);

    /**
     * 更新商品评价数量
     *
     * @param goodsId 商品ID
     * @param skuId   skuID
     */
    void updateGoodsCommentNum(String goodsId, String skuId);

    /**
     * 更新商品的购买数量
     *
     * @param goodsId  商品ID
     * @param buyCount 购买数量
     */
    void updateGoodsBuyCount(String goodsId, int buyCount);

    /**
     * 批量更新商品的店铺信息
     *
     * @param store 店铺信息
     */
    void updateStoreDetail(Store store);

    /**
     * 统计店铺的商品数量
     *
     * @param storeId 店铺id
     * @return 商品数量
     */
    long countStoreGoodsNum(String storeId);

    /**
     * 同步商品分类名称
     *
     * @param categoryId 分类ID
     */
    void categoryGoodsName(String categoryId);

    /**
     * 添加商品评价数量
     *
     * @param commentNum 评价数量
     * @param goodsId    商品ID
     */
    void addGoodsCommentNum(Integer commentNum, String goodsId);

    /**
     * 定时上/下架商品
     *
     * @param goodsIds    商品ID集合
     * @param status      上下架状态
     * @param triggerTime 触发时间（到秒，Date 类型）
     * @param reason      原因
     */
    void scheduleGoodsMarket(List<String> goodsIds, GoodsStatusEnum status, java.util.Date triggerTime, String reason);

    /**
     * 取消商品定时上下架计划，不改变商品当前上下架状态
     * 商家仅可取消本店商品的计划，管理员可取消所有店铺商品的计划。
     *
     * @param goodsId 商品ID
     * @param status  计划类型：UPPER定时上架，DOWN定时下架
     */
    void cancelGoodsMarketSchedule(String goodsId, GoodsStatusEnum status);

}
