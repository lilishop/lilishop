package cn.lili.modules.promotion.entity.dos;

import cn.lili.modules.promotion.entity.enums.KanJiaStatusEnum;
import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;

import java.math.BigDecimal;


/**
 * 砍价活动参与实体类
 *
 * @author qiuqiu
 * @since 2020-7-1 10:44 上午
 */
@EqualsAndHashCode(callSuper = true)
@Data
@TableName("li_kanjia_activity")
@Schema(description = "砍价活动参与对象")
public class KanjiaActivity extends BaseEntity {


    private static final long serialVersionUID = -1583030890805926292L;

    @Schema(description = "砍价商品id")
    private String kanjiaActivityGoodsId;

    @Schema(description = "发起砍价活动客户id")
    private String memberId;

    @Schema(description = "发起砍价活动客户名称")
    private String memberName;

    @Schema(description = "剩余购买金额（元）")
    private BigDecimal surplusPrice;

    @Schema(description = "砍价最低购买金额（元）")
    private BigDecimal purchasePrice;

    @Schema(description = "砍价商品skuId")
    private String skuId;

    @Schema(description = "货品名称")
    private String goodsName;

    @Schema(description = "缩略图")
    private String thumbnail;

    /**
     * @see KanJiaStatusEnum
     */
    @Schema(description = "砍价活动状态")
    private String status;


}