package cn.lili.modules.goods.service;

import cn.lili.modules.goods.entity.dos.GoodsUnit;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;
import java.util.List;

/**
 * 商品计量单位业务层
 *
 * @author Bulbasaur
 * @since 2020/11/26 16:12
 */
public interface GoodsUnitService {

    /**
     * 根据ID查询商品计量单位
     *
     * @param id 计量单位ID
     * @return 商品计量单位
     */
    GoodsUnit getById(String id);

    /**
     * 查询全部商品计量单位
     *
     * @return 商品计量单位列表
     */
    List<GoodsUnit> list();

    /**
     * 分页查询商品计量单位
     *
     * @param page 分页对象
     * @return 分页结果
     */
    IPage<GoodsUnit> page(IPage<GoodsUnit> page);

    /**
     * 新增商品计量单位
     *
     * @param goodsUnit 商品计量单位
     * @return 是否新增成功
     */
    boolean save(GoodsUnit goodsUnit);

    /**
     * 更新商品计量单位
     *
     * @param goodsUnit 商品计量单位
     * @return 是否更新成功
     */
    boolean updateById(GoodsUnit goodsUnit);

    /**
     * 批量删除商品计量单位
     *
     * @param ids 计量单位ID集合
     * @return 是否删除成功
     */
    boolean removeByIds(Collection<String> ids);

}
