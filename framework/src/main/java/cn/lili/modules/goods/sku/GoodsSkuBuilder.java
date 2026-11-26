package cn.lili.modules.goods.sku;

import cn.hutool.core.convert.Convert;
import cn.hutool.core.lang.Assert;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.modules.goods.entity.dos.Goods;
import cn.lili.modules.goods.entity.dos.GoodsSku;
import cn.lili.modules.goods.util.GoodsCodeGenerator;
import org.springframework.stereotype.Component;

import java.math.BigDecimal;
import java.util.*;

import com.alibaba.fastjson2.JSON;

/**
 * @author paulG
 * @since 2022/5/20
 **/
@Component
public class GoodsSkuBuilder {


    private static final String IMAGES_KEY = "images";

    /**
     * 发品/编辑时随 SKU 一并提交、但不属于规格维度的字段。
     */
    private static final Set<String> IGNORE_SKU_META_KEYS = Set.of(
            "id", "sn", "cost", "price", "quantity", "weight", "alertQuantity",
            "specList", "slotCapacities", "goodsGalleryList"
    );


    /**
     * 构建商品sku
     *
     * @param goods   商品
     * @param skuInfo sku信息列表
     * @return 商品sku
     */
    public static GoodsSku build(Goods goods, Map<String, Object> skuInfo) {
        GoodsSku goodsSku = new GoodsSku(goods);
        builderSingle(goodsSku, skuInfo);
        return goodsSku;
    }

    /**
     * 批量构建商品sku
     *
     * @param goods 商品
     * @return 商品sku
     */
    public static List<GoodsSku> buildBatch(Goods goods, List<Map<String, Object>> skuList) {
        Assert.notEmpty(skuList, "skuList不能为空");
        Assert.notNull(goods, "goods不能为空");
        List<GoodsSku> goodsSkus = new ArrayList<>();
        for (Map<String, Object> skuInfo : skuList) {
            GoodsSku goodsSku = new GoodsSku(goods);
            builderSingle(goodsSku, skuInfo);
            goodsSkus.add(goodsSku);
        }
        return goodsSkus;
    }


    private static void builderSingle(GoodsSku goodsSku, Map<String, Object> skuInfo) {
        Assert.notNull(goodsSku, "goodsSku不能为空");
        Assert.notEmpty(skuInfo, "skuInfo不能为空");
        //规格简短信息
        StringBuilder simpleSpecs = new StringBuilder();
        //商品名称
        StringBuilder goodsName = new StringBuilder(goodsSku.getGoodsName());
        //规格值
        Map<String, Object> specMap = new LinkedHashMap<>();

        //获取规格信息
        for (Map.Entry<String, Object> spec : skuInfo.entrySet()) {
            if (IGNORE_SKU_META_KEYS.contains(spec.getKey()) || spec.getValue() == null) {
                continue;
            }
            // 保存新增规格信息
            specMap.put(spec.getKey(), spec.getValue());
            if (!IMAGES_KEY.equals(spec.getKey()) && isScalarSpecValue(spec.getValue())) {
                //设置商品名称
                goodsName.append(" ").append(spec.getValue());
                //规格简短信息
                simpleSpecs.append(" ").append(spec.getValue());
            }
        }
        //设置规格信息
        goodsSku.setGoodsName(goodsName.toString());


        //规格信息
        goodsSku.setId(Convert.toStr(skuInfo.get("id"), ""));
        //SKU编码：已有值保留（编辑场景），为空则自动生成
        String sn = Convert.toStr(skuInfo.get("sn"));
        goodsSku.setSn(CharSequenceUtil.isBlank(sn) ? GoodsCodeGenerator.skuCode() : sn);
        goodsSku.setWeight(Convert.toDouble(skuInfo.get("weight"), 0D));
        goodsSku.setPrice(Convert.toBigDecimal(skuInfo.get("price"), BigDecimal.ZERO));
        goodsSku.setCost(Convert.toBigDecimal(skuInfo.get("cost"), BigDecimal.ZERO));
        goodsSku.setQuantity(Convert.toInt(skuInfo.get("quantity"), 0));
        goodsSku.setSpecs(JSON.toJSONString(specMap));
        goodsSku.setSimpleSpecs(simpleSpecs.toString());
        goodsSku.setAlertQuantity(Convert.toInt(skuInfo.get("alertQuantity"), 0));
    }

    private static boolean isScalarSpecValue(Object value) {
        return value instanceof CharSequence
                || value instanceof Number
                || value instanceof Boolean
                || value instanceof Character;
    }

}
