package cn.lili.modules.statistics.entity.vo;

import com.fasterxml.jackson.annotation.JsonFormat;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import org.springframework.format.annotation.DateTimeFormat;

import java.math.BigDecimal;
import java.util.Date;

/**
 * 订单统计数据VO
 *
 * @author Bulbasaur
 * @since 2020/12/9 17:13
 */
@Data
public class OrderStatisticsDataVO {

    @Schema(description = "店铺")
    private String storeName;

    @Schema(description = "购买人")
    private String memberName;

    @Schema(description = "订单金额（元）")
    private BigDecimal price;

    @JsonFormat(timezone = "GMT+8", pattern = "yyyy-MM-dd HH:mm:ss")
    @DateTimeFormat(pattern = "yyyy-MM-dd HH:mm:ss")
    @Schema(description = "创建时间")
    private Date createTime;

    @Schema(description = "订单编号")
    private String orderItemSn;
}
