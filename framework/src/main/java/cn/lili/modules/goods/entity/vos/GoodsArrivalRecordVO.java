package cn.lili.modules.goods.entity.vos;

import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;
import java.util.Date;

/**
 * 后台缺货登记通知结果投影，不返回会员ID、联系方式、授权模板码及可能包含内部信息的原始错误。
 * @author Bulbasaur
 * @since 2026-11-23
 */
@Data
public class GoodsArrivalRecordVO {
    @Schema(description = "登记轮次ID，对应li_goods_arrival_registration.id")
    private String id;
    @Schema(description = "登记状态：WAITING PROCESSING NOTIFIED CANCELLED INVALID")
    private String status;
    @Schema(description = "登记时间，Asia/Shanghai，精确到秒")
    private Date createTime;
    @Schema(description = "本次补货通知截止时间，补货起24小时，Asia/Shanghai，不含该时刻；未触发时为空")
    private Date expiresAt;
    @Schema(description = "站内信状态：PENDING RETRY SUCCESS FAILED EXPIRED")
    private String noticeStatus;
    @Schema(description = "站内信已尝试次数，首次加最多三次重试")
    private Integer noticeAttempts;
    @Schema(description = "站内信下次尝试时间，Asia/Shanghai；仅PENDING或RETRY有意义")
    private Date noticeNextAt;
}
