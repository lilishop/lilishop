package cn.lili.modules.goods.entity.dos;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;
import java.util.Date;

/**
 * 与主动补货事务一同落库的到货事件，分页展开登记，避免仅靠提交后事件造成漏通知。
 * @author Bulbasaur
 * @since 2026-11-22
 */
@Data
@EqualsAndHashCode(callSuper = true)
@TableName("li_goods_arrival_event")
public class GoodsArrivalEvent extends BaseEntity {
    @Schema(description = "主动补货规格，对应 li_goods_sku.id")
    private String skuId;
    @Schema(description = "补货持有SKU锁时已存在登记的最大序号，仅处理不大于此值的登记，防止旧事件提醒后登记用户")
    private Long registrationCutoff;
    @Schema(description = "补货发生时刻，Asia/Shanghai；决定登记范围和24小时任务期限")
    private Date occurredAt;
    @Schema(description = "false待展开，true展开完成或24小时过期；重复消费不得重新激活旧任务")
    private Boolean processed;
}
