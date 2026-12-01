package cn.lili.modules.store.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.store.entity.dos.StoreAddress;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * 店铺地址（自提点）详细业务层
 *
 * @author Bulbasaur
 * @since 2020-03-07 09:24:33
 */
public interface StoreAddressService {

    /**
     * 按主键查询自提点
     *
     * @param id 自提点 ID
     * @return 自提点
     */
    StoreAddress getById(String id);

    /**
     * 保存自提点
     *
     * @param storeAddress 自提点
     * @return 是否保存成功
     */
    boolean save(StoreAddress storeAddress);

    /**
     * 按主键更新自提点
     *
     * @param storeAddress 自提点
     * @return 是否更新成功
     */
    boolean updateById(StoreAddress storeAddress);

    /**
     * 获取当前商家的自提点列表
     *
     * @param storeId 店铺 ID
     * @param pageVo  分页
     * @return 自提点列表
     */
    IPage<StoreAddress> getStoreAddress(String storeId, PageVO pageVo);

    /**
     * 添加商家自提点
     *
     * @param storeId      店铺 ID
     * @param storeAddress 自提点
     * @return 自提点
     */
    StoreAddress addStoreAddress(String storeId, StoreAddress storeAddress);

    /**
     * 修改商家自提点
     *
     * @param storeId      店铺 ID
     * @param storeAddress 自提点
     * @return 自提点
     */
    StoreAddress editStoreAddress(String storeId, StoreAddress storeAddress);

    /**
     * 删除商家自提点
     *
     * @param id 自提点ID
     * @return 操作状态
     */
    Boolean removeStoreAddress(String id);
}