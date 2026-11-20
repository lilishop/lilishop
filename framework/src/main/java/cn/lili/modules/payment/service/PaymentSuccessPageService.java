package cn.lili.modules.payment.service;

import cn.lili.modules.payment.entity.dto.PaymentSuccessQuery;
import cn.lili.modules.payment.entity.vo.PaymentSuccessViewVO;

/**
 * 支付成功页应用服务，负责支付归属与状态核验后组织推荐商品和推广入口。
 *
 * @author Bulbasaur
 * @since 2026-11-18
 */
public interface PaymentSuccessPageService {
    /**
     * 查询当前买家支付结果，未经服务端确认时不返回推广内容。
     * @param query 单订单或合并交易的支付上下文
     * @return 安全页面视图，含服务端支付状态与金额
     */
    PaymentSuccessViewVO view(PaymentSuccessQuery query);
}
