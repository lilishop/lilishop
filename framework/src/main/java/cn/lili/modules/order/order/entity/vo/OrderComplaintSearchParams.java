package cn.lili.modules.order.order.entity.vo;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.modules.order.aftersale.entity.enums.ComplaintStatusEnum;
import cn.lili.modules.order.order.entity.dos.OrderComplaint;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import io.swagger.v3.oas.annotations.media.Schema;
import lombok.Data;

/**
 * 订单投诉查询参数
 *
 * @author paulG
 * @since 2020/12/4
 **/
@Data
public class OrderComplaintSearchParams {

    /**
     * @see ComplaintStatusEnum
     */
    @Schema(description = "交易投诉状态")
    private String status;

    @Schema(description = "订单号")
    private String orderSn;

    @Schema(description = "精确匹配li_after_sale.sn，历史订单投诉无售后单号")
    private String afterSaleSn;

    @Schema(description = "true仅查未结束投诉，排除CANCEL已撤销和COMPLETE已完成；默认查询全部")
    private Boolean activeOnly;

    @Schema(description = "客户id")
    private String memberId;

    @Schema(description = "客户名称")
    private String memberName;

    @Schema(description = "商家id")
    private String storeId;

    @Schema(description = "商家名称")
    private String storeName;

    /** 构建按用户、店铺、订单及精确售后单号隔离的投诉查询条件，可仅查询未结束投诉。 */
    public LambdaQueryWrapper<OrderComplaint> lambdaQueryWrapper() {
        LambdaQueryWrapper<OrderComplaint> queryWrapper = new LambdaQueryWrapper<>();
        if (CharSequenceUtil.isNotBlank(afterSaleSn)) {
            queryWrapper.eq(OrderComplaint::getAfterSaleSn, afterSaleSn);
        }
        if (Boolean.TRUE.equals(activeOnly)) {
            queryWrapper.notIn(OrderComplaint::getComplainStatus, ComplaintStatusEnum.CANCEL.name(), ComplaintStatusEnum.COMPLETE.name());
        }
        if (CharSequenceUtil.isNotEmpty(status)) {
            queryWrapper.eq(OrderComplaint::getComplainStatus, status);
        }
        if (CharSequenceUtil.isNotEmpty(orderSn)) {
            queryWrapper.like(OrderComplaint::getOrderSn, orderSn);
        }
        if (CharSequenceUtil.isNotEmpty(storeName)) {
            queryWrapper.like(OrderComplaint::getStoreName, storeName);
        }
        if (CharSequenceUtil.isNotEmpty(storeId)) {
            queryWrapper.eq(OrderComplaint::getStoreId, storeId);
        }
        if (CharSequenceUtil.isNotEmpty(memberName)) {
            queryWrapper.like(OrderComplaint::getMemberName, memberName);
        }
        if (CharSequenceUtil.isNotEmpty(memberId)) {
            queryWrapper.eq(OrderComplaint::getMemberId, memberId);
        }
        queryWrapper.eq(OrderComplaint::getDeleteFlag, false);
        queryWrapper.orderByDesc(OrderComplaint::getCreateTime);
        return queryWrapper;
    }


}
