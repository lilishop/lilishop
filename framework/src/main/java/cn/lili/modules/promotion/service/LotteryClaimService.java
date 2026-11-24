package cn.lili.modules.promotion.service;

import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import cn.lili.common.enums.ClientTypeEnum;

/**
 * 商品领奖履约接口，统一会员归属、14天期限、地址冻结及状态转换。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
public interface LotteryClaimService {
    /**
     * 查询本人奖品信息；到期即时投影为已过期，库存由后台任务释放。
     *
     * @param id 领奖记录ID
     * @param memberId 当前登录会员ID
     * @return 本人的领奖及物流快照
     */
    LotteryClaim detail(String id, String memberId);

    /**
     * 在中奖后14天内提交本人收货地址，保存冻结快照并原子创建零现金奖品订单，同地址重试复用原订单。
     *
     * @param id 领奖记录ID
     * @param memberId 当前登录会员ID
     * @param addressId 本人收货地址ID
     * @param client 下单客户端来源，H5、PC、WECHAT_MP、APP或UNKNOWN；仅用于来源展示，不作为身份依据
     * @return 已提交地址的领奖记录
     */
    LotteryClaim claim(String id, String memberId, String addressId, ClientTypeEnum client);

    /**
     * 通过关联订单登记包邮发货，相同物流请求可重复确认，已发货禁止覆盖物流。
     *
     * @param id 领奖记录ID
     * @param logisticsId 已启用物流公司ID
     * @param logisticsNo 运单号
     * @return 已发货记录
     */
    LotteryClaim ship(String id, String logisticsId, String logisticsNo);

    /**
     * 当前会员确认已发货奖品收货，按中奖时售卖价给所属商家入账；重复确认不重复结算。
     *
     * @param id 领奖记录ID
     * @param memberId 当前登录会员ID
     * @return 已完成记录
     */
    LotteryClaim receive(String id, String memberId);

    /**
     * 为仍未填地址且有效的奖品写站内信，消息和发送标记共同提交，失败可重试。
     *
     * @param id 领奖记录ID
     */
    void notifyPending(String id);

    /**
     * 关闭到期未填地址记录并归还一件商品，已填地址的奖品不受截止时间影响。
     *
     * @param id 领奖记录ID
     */
    void expire(String id);
}
