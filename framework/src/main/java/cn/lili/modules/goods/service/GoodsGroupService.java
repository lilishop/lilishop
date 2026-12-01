/**
 * 作者：mike
 * 日期：2026-03-30
 */
package cn.lili.modules.goods.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.goods.entity.dos.GoodsGroup;
import com.baomidou.mybatisplus.core.metadata.IPage;

/**
 * 商品分组业务服务接口（Service）。
 *
 * @author mike
 * @date 2026-03-30
 */
public interface GoodsGroupService {

    /**
     * 根据ID查询商品分组。
     *
     * @param id 分组ID
     * @return 商品分组
     */
    GoodsGroup getById(String id);

    /**
     * 新增商品分组。
     *
     * @param goodsGroup 商品分组
     * @return 是否新增成功
     */
    boolean save(GoodsGroup goodsGroup);

    /**
     * 根据ID更新商品分组。
     *
     * @param goodsGroup 商品分组
     * @return 是否更新成功
     */
    boolean updateById(GoodsGroup goodsGroup);

    /**
     * 根据ID删除商品分组。
     *
     * @param id 分组ID
     * @return 是否删除成功
     */
    boolean removeById(String id);

    /**
     * 管理端分页查询商品分组。
     *
     * @param pageVO 分页参数
     * @return 商品分组分页数据
     */
    IPage<GoodsGroup> getByPage(PageVO pageVO);

}
