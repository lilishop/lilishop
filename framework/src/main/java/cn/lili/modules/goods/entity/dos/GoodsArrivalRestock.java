package cn.lili.modules.goods.entity.dos;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

/**
 * 后台新增补货入口的幂等操作凭据，与库存同事务提交，网络重试不重复增加库存。
 * @author Bulbasaur
 * @since 2026-11-22
 */
@Data
@EqualsAndHashCode(callSuper = true)
@TableName("li_goods_arrival_restock")
public class GoodsArrivalRestock extends BaseEntity {
    @Schema(description = "补货SKU，对应li_goods_sku.id")
    private String skuId;
    @Schema(description = "增加的整数库存数量，同一请求ID不允许改变")
    private Integer quantity;
    @Schema(description = "服务端当前操作人用户名，同一请求ID不允许跨操作人复用")
    private String operator;
}
