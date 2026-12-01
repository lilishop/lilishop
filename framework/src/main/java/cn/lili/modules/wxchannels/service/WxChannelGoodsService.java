package cn.lili.modules.wxchannels.service;

import cn.lili.modules.wxchannels.entity.dos.WxChannelGoods;
import cn.lili.modules.wxchannels.entity.dto.WxChannelGoodsSearchParams;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.util.Collection;
import java.util.List;

/**
 * 视频号小店-商品镜像 服务接口
 *
 * 职责：
 * - 提供视频号商品镜像分页查询能力（名称模糊、状态筛选）；
 * - 保持与商城商品的库存、上下架状态同步（由消费者负责写入，本接口只读）。
 */
public interface WxChannelGoodsService {

    /**
     * 按条件查询单条视频号商品镜像
     *
     * @param queryWrapper 查询条件
     * @return 视频号商品镜像
     */
    WxChannelGoods getOne(Wrapper<WxChannelGoods> queryWrapper);

    /**
     * 按条件查询视频号商品镜像列表
     *
     * @param queryWrapper 查询条件
     * @return 视频号商品镜像列表
     */
    List<WxChannelGoods> list(Wrapper<WxChannelGoods> queryWrapper);

    /**
     * 保存或更新视频号商品镜像
     *
     * @param entity 商品镜像实体
     * @return 是否成功
     */
    boolean saveOrUpdate(WxChannelGoods entity);

    /**
     * 按主键更新视频号商品镜像
     *
     * @param entity 商品镜像实体
     * @return 是否更新成功
     */
    boolean updateById(WxChannelGoods entity);

    /**
     * 按主键删除视频号商品镜像
     *
     * @param id 主键ID
     * @return 是否删除成功
     */
    boolean removeById(String id);

    /**
     * 按主键集合批量删除视频号商品镜像
     *
     * @param ids 主键ID集合
     * @return 是否删除成功
     */
    boolean removeByIds(Collection<String> ids);

    /**
     * 分页查询视频号商品镜像
     *
     * @param params 查询参数（名称模糊、状态、分页/排序）
     * @return 视频号商品分页结果
     */
    IPage<WxChannelGoods> page(WxChannelGoodsSearchParams params);
}
