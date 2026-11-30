package cn.lili.modules.wallet.service;

import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.trade.entity.vo.RechargeQueryVO;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.wallet.entity.dos.Recharge;
import com.baomidou.mybatisplus.core.metadata.IPage;

import java.math.BigDecimal;
import java.util.Date;
import java.util.List;

/**
 * 预存款充值业务层
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
public interface RechargeService {

    /**
     * 创建充值订单
     *
     * @param price 价格
     * @return 预存款充值记录
     */
    Recharge recharge(BigDecimal price);

    /**
     * 查询充值订单列表
     *
     * @param page            分页数据
     * @param rechargeQueryVO 查询条件
     * @return 充值订单分页列表
     */
    IPage<Recharge> rechargePage(PageVO page, RechargeQueryVO rechargeQueryVO);

    /**
     * 支付成功
     *
     * @param sn            充值订单编号
     * @param receivableNo  流水no
     * @param paymentMethod 支付方式
     */
    void paySuccess(String sn, String receivableNo, String paymentMethod);

    /**
     * 充值支付成功入账（含金额一致性核验）
     *
     * @param sn            充值订单编号
     * @param receivableNo  流水no
     * @param paymentMethod 支付方式
     * @param price         实际支付金额
     */
    void paySuccess(String sn, String receivableNo, String paymentMethod, BigDecimal price);

    /**
     * 根据充值订单号查询充值信息
     *
     * @param sn 充值订单号
     * @return 充值订单
     */
    Recharge getRecharge(String sn);

    /**
     * 充值订单取消
     *
     * @param sn 充值订单sn
     */
    void rechargeOrderCancel(String sn);

    /**
     * 查询创建时间不晚于指定截止时间的未支付充值订单编号列表（供超时自动取消任务使用）
     *
     * @param deadline 超时截止时间
     * @return 待取消充值订单编号列表
     */
    List<String> listExpiredUnpaidSns(Date deadline);

    /**
     * 获取周期内的充值金额
     *
     * @param dates             时间区间（起止时间）
     * @param paymentMethodEnum 支付方式（为空则统计全部支付方式）
     * @return 周期内充值总金额
     */
    BigDecimal getRecharge(Date[] dates, PaymentMethodEnum paymentMethodEnum);
}
