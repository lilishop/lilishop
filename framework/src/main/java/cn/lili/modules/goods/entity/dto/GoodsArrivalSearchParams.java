package cn.lili.modules.goods.entity.dto;

import cn.lili.common.vo.PageVO;
import io.swagger.v3.oas.annotations.media.Schema;
import jakarta.validation.constraints.Pattern;
import jakarta.validation.constraints.Size;
import lombok.Data;
import lombok.EqualsAndHashCode;

/**
 * 后台缺货登记筛选参数，商家端店铺范围始终由服务端会话覆盖，排序不接受客户端拼接。
 * @author Bulbasaur
 * @since 2026-11-23
 */
@Data
@EqualsAndHashCode(callSuper = true)
public class GoodsArrivalSearchParams extends PageVO {
    @Schema(description = "商品名称模糊查询，不超过100字符")
    @Size(max = 100)
    private String goodsName;
    @Schema(description = "SKU精确查询，对应li_goods_sku.id")
    @Size(max = 64)
    private String skuId;
    @Schema(description = "店铺筛选，对应li_store.id；仅运营端使用，商家端忽略此输入")
    @Size(max = 64)
    private String storeId;
    @Schema(description = "登记状态，空为全部；WAITING等待 PROCESSING通知中 NOTIFIED已提醒 CANCELLED取消 INVALID失效")
    @Pattern(regexp = "^$|WAITING|PROCESSING|NOTIFIED|CANCELLED|INVALID")
    private String status;
}
