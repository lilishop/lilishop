package cn.lili.modules.goods.mapper;

import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.entity.dto.GoodsSkuDTO;
import cn.lili.modules.goods.entity.dto.GoodsSkuStockDTO;
import cn.lili.modules.order.order.entity.dto.OrderExportDTO;
import cn.lili.modules.order.order.entity.vo.OrderSimpleVO;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.mapper.BaseMapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Constants;
import org.apache.ibatis.annotations.Insert;
import org.apache.ibatis.annotations.Param;
import org.apache.ibatis.annotations.Select;
import org.apache.ibatis.annotations.Update;

import java.util.List;

/**
 * 规格项数据处理层
 *
 * @author pikachu
 * @since 2020-02-18 15:18:56
 */
public interface GoodsSkuMapper extends BaseMapper<GoodsSku> {

    /**
     * 抽奖事务锁定商品规格，包含逻辑删除项以支持释放中奖预留库存。
     *
     * @param id 商品规格ID
     * @return 当前商品规格，不存在时为null
     */
    @Select("SELECT * FROM li_goods_sku WHERE id=#{id} FOR UPDATE")
    GoodsSku lockLotterySku(@Param("id") String id);

    /**
     * 根据商品id获取全部skuId的集合
     *
     * @param goodsId goodsId
     * @return 全部skuId的集合
     */
    @Select("SELECT id FROM li_goods_sku WHERE goods_id = #{goodsId}")
    List<String> getGoodsSkuIdByGoodsId(String goodsId);

    /**
     * 分页查询商品skuDTO
     *
     * @param page         分页
     * @param queryWrapper 查询条件
     * @return 售后VO分页
     */
    /**
     * 搜索列表分页：gs.* + SPU params/create_time + 品牌名 logo；WHERE/ORDER BY 来自 ew.customSqlSegment。
     */
      @Select("SELECT gs.*, g.params as params, g.create_time AS goods_create_time, " +
            "CASE WHEN gs.brand_id = '0' THEN NULL ELSE b.name END as brand_name, " +
            "CASE WHEN gs.brand_id = '0' THEN NULL ELSE b.logo END as brand_logo " +
            "FROM li_goods_sku gs " +
            "inner join li_goods g on gs.goods_id = g.id " +
            "left join li_brand b on gs.brand_id = b.id and gs.brand_id != '0' and b.delete_flag = 0 " +
            "${ew.customSqlSegment}")
    IPage<GoodsSkuDTO> queryByParams(IPage<GoodsSkuDTO> page, @Param(Constants.WRAPPER) Wrapper<GoodsSkuDTO> queryWrapper);

    @Select("SELECT id as sku_id, quantity, goods_id,simple_specs,sn,goods_name FROM li_goods_sku ${ew.customSqlSegment}")
    List<GoodsSkuStockDTO> queryStocks(@Param(Constants.WRAPPER) Wrapper<GoodsSku> queryWrapper);

    /**
     * 库存原子增加
     */
    @Update("UPDATE li_goods_sku SET quantity = quantity + #{quantity} WHERE id = #{skuId}")
    int increaseStock(@Param("skuId") String skuId, @Param("quantity") Integer quantity);

    /**
     * 库存原子扣减，库存不足时影响行数为 0
     */
    @Update("UPDATE li_goods_sku SET quantity = quantity - #{quantity} WHERE id = #{skuId} AND quantity >= #{quantity}")
    int reduceStock(@Param("skuId") String skuId, @Param("quantity") Integer quantity);

    /**
     * 品牌 selector：候选集与列表共用 WHERE，额外排除 brand_id = '0'。
     */
    @Select("SELECT DISTINCT gs.brand_id, b.name AS brand_name, b.logo AS brand_logo FROM li_goods_sku gs "
            + "INNER JOIN li_goods g ON gs.goods_id = g.id "
            + "LEFT JOIN li_brand b ON gs.brand_id = b.id AND gs.brand_id <> '0' AND b.delete_flag = 0 "
            + "${ew.customSqlSegment}")
    List<GoodsSkuDTO> selectSelectorBrands(@Param(Constants.WRAPPER) Wrapper<GoodsSkuDTO> queryWrapper);

    /**
     * 分类 selector：只取 distinct category_path，名称由调用方批量解析。
     */
    @Select("SELECT DISTINCT gs.category_path FROM li_goods_sku gs "
            + "INNER JOIN li_goods g ON gs.goods_id = g.id "
            + "${ew.customSqlSegment}")
    List<String> selectSelectorCategoryPaths(@Param(Constants.WRAPPER) Wrapper<GoodsSkuDTO> queryWrapper);

}