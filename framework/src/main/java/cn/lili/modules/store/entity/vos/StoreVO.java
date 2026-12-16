package cn.lili.modules.store.entity.vos;

import cn.lili.modules.store.entity.dos.Store;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

import java.math.BigDecimal;

/**
 * 店铺VO
 *
 * @author pikachu
 * @since 2020-03-07 17:02:05
 */
@Data
@EqualsAndHashCode(callSuper = false)
public class StoreVO extends Store {

    @Schema(description = "登录用户的昵称")
    private String nickName;

    @Schema(description = "订单总数")
    private Long orderNum;

    @Schema(description = "平台佣金收取方式：CATEGORY按商品分类，STORE按店铺统一比例；关联 li_store_detail.commission_mode")
    private String commissionMode;

    @Schema(description = "店铺统一平台佣金比例，单位百分数（0-100）；关联 li_store_detail.commission_rate")
    private BigDecimal commissionRate;

}
