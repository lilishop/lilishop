package cn.lili.modules.promotion.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.modules.member.entity.dos.MemberAddress;
import cn.lili.modules.member.service.MemberAddressService;
import cn.lili.modules.message.entity.dos.MemberMessage;
import cn.lili.modules.message.service.MemberMessageService;
import cn.lili.modules.promotion.entity.dos.LotteryClaim;
import cn.lili.common.enums.ClientTypeEnum;
import cn.lili.modules.promotion.mapper.LotteryClaimMapper;
import cn.lili.modules.promotion.service.LotteryClaimService;
import cn.lili.modules.promotion.support.LotteryGoodsSupport;
import cn.lili.modules.promotion.support.LotteryOrderSupport;
import cn.lili.modules.order.order.service.OrderService;
import lombok.RequiredArgsConstructor;
import org.springframework.beans.BeanUtils;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Propagation;
import org.springframework.transaction.annotation.Transactional;
import java.time.Clock;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.Date;
import java.util.Objects;

/**
 * 商品领奖履约，行锁保护会员归属、14天地址期限、冻结地址及发货幂等。
 * 地址提交原子生成零现金奖品订单，复用商家发货和买家收货，按中奖售价结算且不再次扣商品库存。
 * 待领奖消息与发送标记共同提交，通知异常不回滚已完成中奖，后台独立事务补偿。
 *
 * @author Bulbasaur
 * @since 2026-11-24
 */
@Service
@RequiredArgsConstructor
public class LotteryClaimServiceImpl implements LotteryClaimService {
    /** 抽奖领奖记录持久层 */
    private final LotteryClaimMapper claims;
    /** 会员收货地址服务 */
    private final MemberAddressService addresses;
    /** 会员站内信服务 */
    private final MemberMessageService messages;
    /** 抽奖商品库存支撑组件 */
    private final LotteryGoodsSupport goods;
    /** 抽奖奖品订单支撑组件 */
    private final LotteryOrderSupport lotteryOrders;
    /** 订单服务 */
    private final OrderService orderService;
    private Clock clock = Clock.systemUTC();

    /**
     * 查询本人奖品，截止时即时投影为已过期，不依赖库存释放任务是否成功。
     *
     * @param id 领奖记录ID
     * @param memberId 当前登录会员ID
     * @return 本人的领奖及物流快照
     */
    @Override
    public LotteryClaim detail(String id, String memberId) {
        LotteryClaim row = claims.selectById(id);
        require(row != null && Objects.equals(memberId, row.getMemberId()), "奖品不存在或不属于当前会员");
        LotteryClaim view = new LotteryClaim();
        BeanUtils.copyProperties(row, view);
        lotteryOrders.attach(view);
        if ("PENDING_ADDRESS".equals(view.getStatus()) && !view.getDeadline().after(now())) view.setStatus("EXPIRED");
        return view;
    }

    /**
     * 在截止时刻前读取本人地址并保存冻结快照，冻结地址与奖品订单共同提交，同地址重复提交不生成第二份订单。
     *
     * @param id 领奖记录ID
     * @param memberId 当前登录会员ID
     * @param addressId 本人地址ID
     * @param client 下单客户端来源，取值H5、PC、WECHAT_MP、APP或UNKNOWN；重试保留首次订单来源
     * @return 已提交地址的领奖记录
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public LotteryClaim claim(String id, String memberId, String addressId, ClientTypeEnum client) {
        LotteryClaim row = own(id, memberId);
        if (!"PENDING_ADDRESS".equals(row.getStatus())) {
            require(!"EXPIRED".equals(row.getStatus()) && Objects.equals(row.getAddressId(), addressId), "奖品已提交地址或已过期，不能更改");
            if ("PENDING_SHIPMENT".equals(row.getStatus())) lotteryOrders.create(row, client);
            else lotteryOrders.attach(row);
            return row;
        }
        require(row.getDeadline().after(now()), "领奖已超过14天，不能再提交地址");
        MemberAddress address = addresses.getMemberAddress(addressId);
        require(address != null && !Boolean.TRUE.equals(address.getDeleteFlag()) && Objects.equals(address.getMemberId(), memberId), "收货地址不存在或不属于当前会员");
        require(text(address.getName(), 64) && text(address.getMobile(), 20) && address.getMobile().matches("\\+?[0-9 -]{6,20}")
                && text(address.getConsigneeAddressPath(), 255) && text(address.getConsigneeAddressIdPath(), 255)
                && text(address.getDetail(), 512), "请完善收件人、手机号及收货地址");
        row.setAddressId(addressId);
        row.setReceiverName(address.getName()); row.setReceiverMobile(address.getMobile());
        row.setAddressPath(address.getConsigneeAddressPath()); row.setAddressIdPath(address.getConsigneeAddressIdPath());
        row.setAddressDetail(address.getDetail()); row.setClaimedAt(now()); row.setStatus("PENDING_SHIPMENT");
        lotteryOrders.create(row, client);
        save(row);
        return row;
    }

    /**
     * 仅待发货状态可登记物流；地址提交后不再受14天期限影响，相同物流重试返回原结果。
     *
     * @param id 领奖记录ID
     * @param logisticsId 已启用物流公司ID
     * @param logisticsNo 运单号
     * @return 已发货记录
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public LotteryClaim ship(String id, String logisticsId, String logisticsNo) {
        require(text(logisticsNo, 64) && logisticsNo.matches("[A-Za-z0-9-]{1,64}"), "请填写有效物流运单号");
        LotteryClaim row = claims.selectById(id);
        require(row != null, "奖品领奖记录不存在");
        lotteryOrders.attach(row);
        require(row.getOrderSn() != null, "请先生成奖品订单后发货");
        if ("SHIPPED".equals(row.getStatus()) || "COMPLETED".equals(row.getStatus())) {
            require(Objects.equals(logisticsId, row.getLogisticsId()) && Objects.equals(logisticsNo, row.getLogisticsNo()), "奖品已发货，不允许覆盖物流");
            return row;
        }
        require("PENDING_SHIPMENT".equals(row.getStatus()), "当前奖品订单状态不能发货");
        orderService.delivery(row.getOrderSn(), logisticsNo, logisticsId);
        return claims.selectById(id);
    }

    /**
     * 本人已发货奖品可确认收货，重复确认不重复变更或结算；收货状态和结算流水必须共同提交。
     *
     * @param id 领奖记录ID
     * @param memberId 当前登录会员ID
     * @return 已完成记录
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public LotteryClaim receive(String id, String memberId) {
        // 先只读校验归属，再走订单行、领奖行锁顺序，避免与商家发货形成反向锁。
        LotteryClaim row = detail(id, memberId);
        if ("COMPLETED".equals(row.getStatus())) return row;
        require("SHIPPED".equals(row.getStatus()), "奖品尚未发货，不能确认收货");
        require(row.getOrderSn() != null, "奖品订单不存在");
        orderService.complete(row.getOrderSn());
        return detail(id, memberId);
    }

    /**
     * 固定领奖ID作为消息主键，消息与发送标记同事务写入，失败可安全重试。
     *
     * @param id 领奖记录ID
     */
    @Override
    @Transactional(propagation = Propagation.REQUIRES_NEW, rollbackFor = Exception.class)
    public void notifyPending(String id) {
        LotteryClaim row = lock(id);
        if (!"PENDING_ADDRESS".equals(row.getStatus()) || Boolean.TRUE.equals(row.getNoticeSent()) || !row.getDeadline().after(now())) return;
        MemberMessage message = new MemberMessage();
        message.setId(row.getId()); message.setMemberId(row.getMemberId()); message.setMessageId(row.getId());
        message.setTitle("抽奖中奖，请填写收货地址");
        String deadline = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss").withZone(ZoneId.of("Asia/Shanghai")).format(row.getDeadline().toInstant());
        message.setContent("您在「" + row.getActivityName() + "」中获得「" + row.getPrizeName() + "」。请于北京时间" + deadline + "前填写收货地址，点击消息即可领奖。");
        message.setBusinessType("LOTTERY_CLAIM"); message.setBusinessId(row.getId());
        require(messages.save(message), "写入待领奖站内信失败");
        row.setNoticeSent(true);
        save(row);
    }

    /**
     * 到期关闭与库存释放共同提交，失败保留待填状态供重试，重复执行不重复还库存。
     *
     * @param id 领奖记录ID
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public void expire(String id) {
        LotteryClaim row = lock(id);
        if ("PENDING_ADDRESS".equals(row.getStatus()) && !row.getDeadline().after(now())) {
            goods.release(row.getSkuId(), row.getId());
            row.setStatus("EXPIRED");
            save(row);
        }
    }

    /**
     * 从统一时钟获取业务时刻，便于验证截止边界。
     *
     * @return 当前时刻
     */
    private Date now() { return Date.from(clock.instant()); }

    /**
     * 归属校验必须早于地址读取及幂等返回。
     *
     * @param id 领奖记录ID
     * @param memberId 当前登录会员ID
     * @return 已锁定且归属本人的记录
     */
    private LotteryClaim own(String id, String memberId) {
        LotteryClaim row = lock(id);
        require(Objects.equals(memberId, row.getMemberId()), "奖品不存在或不属于当前会员");
        return row;
    }

    /**
     * 锁定未删除领奖记录至事务结束。
     *
     * @param id 领奖记录ID
     * @return 当前记录
     */
    private LotteryClaim lock(String id) {
        LotteryClaim row = claims.lock(id);
        require(row != null, "领奖记录不存在");
        return row;
    }

    /**
     * 拒绝静默保存失败，由调用事务整体回滚。
     *
     * @param row 待更新的领奖记录
     */
    private void save(LotteryClaim row) { require(claims.updateById(row) == 1, "领奖状态更新失败"); }

    /**
     * 检查必填文本及快照长度。
     *
     * @param value 待校验文本
     * @param max 最大字符数
     * @return 是否有效
     */
    private static boolean text(String value, int max) { return value != null && !value.isBlank() && value.length() <= max; }

    /**
     * 业务约束不满足时终止事务。
     *
     * @param valid 是否满足业务约束
     * @param message 业务说明
     */
    private static void require(boolean valid, String message) { if (!valid) throw new ServiceException(ResultCode.PARAMS_ERROR, message); }
}
