package cn.lili.modules.order.cart.entity.dto;

import cn.lili.modules.promotion.entity.dos.MemberCoupon;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.AllArgsConstructor;
import lombok.Data;
import lombok.NoArgsConstructor;

import java.io.Serializable;
import java.math.BigDecimal;
import java.util.Map;

/**
 * 优惠券选中信息与十进制结算分摊基数，金额单位为元。
 * 渲染时按既有规则刷新适用商品净额；此对象不代表已完成支付的成交金额。
 *
 * @author Chopper
 * @since 2020-03-25 2:30 下午
 */
@Data
@NoArgsConstructor
@AllArgsConstructor
public class MemberCouponDTO implements Serializable {


    private static final long serialVersionUID = 8276369124551043085L;
    @Schema(description = "优惠券分摊基数，值为十进制元金额；购物车键为li_goods_sku.id，整笔跨店结算键为li_store.id；渲染时按当前计价规则刷新")
    private Map<String, BigDecimal> skuDetail;

    @Schema(description = "已选会员优惠券，对应li_member_coupon记录；资格及抵扣结果以服务端校验为准")
    private MemberCoupon memberCoupon;

}
