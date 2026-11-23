package cn.lili.modules.goods.entity.dos;

import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.*;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;
import java.util.Date;

/**
 * 按会员及 SKU 保存一轮到货登记与渠道任务，历史轮次保留，站内信成功后允许下一轮登记。
 * 仅保存站内信任务，历史库保留的微信列不再映射、查询或发送。
 * @author Bulbasaur
 * @since 2026-11-22
 */
@Data
@EqualsAndHashCode(callSuper = true)
@TableName("li_goods_arrival_registration")
public class GoodsArrivalRegistration extends BaseEntity {
    @TableField(insertStrategy = FieldStrategy.NEVER, updateStrategy = FieldStrategy.NEVER)
    @Schema(description = "数据库生成的递增登记序号，补货时快照其上限，避免毫秒相等或节点时钟差造成登记范围错误")
    private Long registrationSequence;
    @Schema(description = "登记会员，对应 li_member.id")
    private String memberId;
    @Schema(description = "商品，对应 li_goods.id")
    private String goodsId;
    @Schema(description = "具体规格，对应 li_goods_sku.id")
    private String skuId;
    @Schema(description = "WAITING等待补货 PROCESSING通知中 NOTIFIED站内信成功 CANCELLED取消 INVALID失效；终态不恢复为有效登记")
    private String status;
    @TableField(updateStrategy = FieldStrategy.ALWAYS)
    @Schema(description = "有效登记为1，已提醒或终止为NULL；会员、SKU、此列联合唯一")
    private Integer activeSlot;
    @Schema(description = "补货事件，对应 li_goods_arrival_event.id；仅主动补货可赋值")
    private String eventId;
    @Schema(description = "本次通知截止时间，补货时刻加24小时，Asia/Shanghai，右端不包含")
    private Date expiresAt;
    @Schema(description = "站内信状态：PENDING RETRY SUCCESS FAILED EXPIRED；成功不可重发")
    private String noticeStatus;
    @Schema(description = "站内信已尝试次数，首次加最多三次重试")
    private Integer noticeAttempts;
    @Schema(description = "站内信下次尝试时间，Asia/Shanghai")
    private Date noticeNextAt;
    @Schema(description = "站内信最近失败原因，最多500字符")
    private String noticeError;
}
