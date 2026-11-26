package cn.lili.modules.order.order.service;

import java.math.BigDecimal;

import cn.lili.modules.order.cart.entity.dto.TradeDTO;
import cn.lili.modules.order.order.entity.dos.Trade;
import com.baomidou.mybatisplus.extension.service.IService;

/**
 * 交易业务层
 *
 * @author Chopper
 * @since 2020/11/17 7:37 下午
 */
public interface TradeService extends IService<Trade> {

    /**
     * 创建交易
     * 1.订单数据校验
     * 2.积分预处理
     * 3.优惠券预处理
     * 4.添加交易
     * 5.添加订单
     * 6.将交易写入缓存供消费者调用
     * 7.发送交易创建消息
     *
     * @param tradeDTO 购物车视图
     * @return 交易
     */
    Trade createTrade(TradeDTO tradeDTO);

    /**
     * 获取交易详情
     *
     * @param sn 交易编号
     * @return 交易详情
     */
    Trade getBySn(String sn);

    /**
     * 整笔交易付款
     *
     * @param tradeSn      交易编号
     * @param receivableNo 第三方流水号
     * @param paymentName  支付方式
     */
    void payTrade(String tradeSn, String paymentName, String receivableNo);

    /**
     * 整笔交易付款（含金额核验）
     *
     * @param tradeSn      交易编号
     * @param paymentName  支付方式
     * @param receivableNo 第三方流水号
     * @param price        实际支付金额，单位元；非空时按原HALF_UP两位小数口径核验，子订单按各自应付金额入账
     */
    void payTrade(String tradeSn, String paymentName, String receivableNo, BigDecimal price);

    /**
     * 重复支付交易原路退款
     *
     * @param tradeSn       交易编号
     * @param paymentMethod 支付方式
     * @param receivableNo  第三方支付流水号
     * @param price         支付金额，单位元；空值或非正值沿用交易实付金额，原路退款仍由原渠道处理
     */
    void refundDuplicatePayment(String tradeSn, String paymentMethod, String receivableNo, BigDecimal price);

}
