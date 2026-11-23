package cn.lili.modules.goods.entity.vos;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import java.util.Date;

/**
 * 后台SKU缺货登记汇总，不包含会员身份和联系方式，待提醒人数跨历史轮次按会员去重。
 * @author Bulbasaur
 * @since 2026-11-23
 */
@Data
public class GoodsArrivalSummaryVO {
    @Schema(description = "SKU，对应li_goods_sku.id")
    private String skuId;
    @Schema(description = "商品，对应li_goods.id")
    private String goodsId;
    @Schema(description = "当前商品名称，SKU移除时显示缺失提示")
    private String goodsName;
    @Schema(description = "当前SKU规格")
    private String specs;
    @Schema(description = "当前商品缩略图")
    private String thumbnail;
    @Schema(description = "当前归属店铺，对应li_store.id")
    private String storeId;
    @Schema(description = "当前SKU记录中的店铺名称")
    private String storeName;
    @Schema(description = "数据库当前整数库存，SKU移除时为空；购买仍以实时可售库存为准")
    private Integer quantity;
    @Schema(description = "全部有效WAITING或PROCESSING登记的去重会员人数，不随状态筛选缩减统计口径")
    private Long pendingCount;
    @Schema(description = "该SKU全部历史登记轮次数，包含已取消和已提醒")
    private Long registrationCount;
    @Schema(description = "站内信成功的登记轮次数")
    private Long noticeSuccessCount;
    @Schema(description = "站内信FAILED的登记轮次数，修复后须核实有效期和状态再重试")
    private Long abnormalCount;
    @Schema(description = "最近一次登记时间，Asia/Shanghai，精确到秒")
    private Date lastRegistrationTime;
    @Schema(description = "SKU存在、未删除且为普通实物或虚拟商品时允许进入补货；提交时后端再次校验")
    private Boolean restockAllowed;
}
