package cn.lili.modules.message.entity.dos;

import cn.lili.modules.message.entity.enums.MessageStatusEnum;
import cn.lili.mybatis.BaseEntity;
import com.baomidou.mybatisplus.annotation.TableName;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import lombok.EqualsAndHashCode;


/**
 * 客户接受消息对象
 *
 * @author Chopper
 * @since 2020-02-25 14:10:16
 */
@Data
@TableName("li_member_message")
@Schema(description = "客户消息")
@EqualsAndHashCode(callSuper = false)
public class MemberMessage extends BaseEntity {

    private static final long serialVersionUID = 1L;

    @Schema(description = "客户id")
    private String memberId;

    @Schema(description = "客户名称")
    private String memberName;

    @Schema(description = "消息标题")
    private String title;

    @Schema(description = "消息内容")
    private String content;

    @Schema(description = "关联消息id")
    private String messageId;
    @Schema(description = "业务跳转类型：GOODS_ARRIVAL到货商品、LOTTERY_CLAIM抽奖领奖；为空沿用普通站内信行为")
    private String businessType;
    @Schema(description = "业务记录ID，GOODS_ARRIVAL对应li_goods_sku.id且messageId为li_goods.id，LOTTERY_CLAIM对应li_lottery_claim.id；打开页面仍校验归属及业务状态")
    private String businessId;

    /**
     * @see MessageStatusEnum
     */
    @Schema(description = "状态")
    private String status = MessageStatusEnum.UN_READY.name();

}
