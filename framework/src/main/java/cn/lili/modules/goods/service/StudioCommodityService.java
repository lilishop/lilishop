package cn.lili.modules.goods.service;

import cn.lili.modules.goods.entity.dos.StudioCommodity;

/**
 * 直播间-商品关联业务层
 *
 * @author Bulbasaur
 * @since 2021/5/17 3:19 下午
 */
public interface StudioCommodityService {

    /**
     * 新增直播间商品关联
     *
     * @param studioCommodity 直播间商品关联
     * @return 是否新增成功
     */
    boolean save(StudioCommodity studioCommodity);

    /**
     * 判断直播间是否已关联指定直播商品
     *
     * @param roomId  直播间房间ID
     * @param goodsId 直播商品ID
     * @return 是否已关联
     */
    boolean existsByRoomIdAndGoodsId(Integer roomId, Integer goodsId);

    /**
     * 删除直播间与指定直播商品的关联
     *
     * @param roomId  直播间房间ID
     * @param goodsId 直播商品ID
     * @return 是否删除成功
     */
    boolean deleteByRoomIdAndGoodsId(Integer roomId, Integer goodsId);

}
