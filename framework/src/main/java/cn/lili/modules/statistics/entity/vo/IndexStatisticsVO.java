package cn.lili.modules.statistics.entity.vo;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

import java.math.BigDecimal;

/**
 * 首页统计内容
 *
 * @author Bulbasaur
 * @since 2020/12/22 14:23
 */
@Data
public class IndexStatisticsVO {

    @Schema(description = "订单总数量")
    private Long orderNum;
    @Schema(description = "商品总数量")
    private Long goodsNum;
    @Schema(description = "客户总数量")
    private Long memberNum;
    @Schema(description = "店铺总数量")
    private Long storeNum;

    @Schema(description = "今日访问数UV")
    private Integer todayUV;
    @Schema(description = "昨日访问数UV")
    private Integer yesterdayUV;
    @Schema(description = "前七日访问数UV")
    private Integer lastSevenUV;
    @Schema(description = "三十日访问数UV")
    private Integer lastThirtyUV;

    @Schema(description = "今日订单数")
    private Long todayOrderNum;
    @Schema(description = "今日下单金额（元）")
    private BigDecimal todayOrderPrice;
    @Schema(description = "今日新增客户数量")
    private Long todayMemberNum;
    @Schema(description = "今日新增商品数量")
    private Long todayGoodsNum;
    @Schema(description = "今日新增店铺数量")
    private Long todayStoreNum;
    @Schema(description = "今日新增评论数量")
    private Long todayMemberEvaluation;
    @Schema(description = "当前在线人数")
    private Long currentNumberPeopleOnline;
}
