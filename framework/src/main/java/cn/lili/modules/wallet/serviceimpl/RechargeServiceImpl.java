package cn.lili.modules.wallet.serviceimpl;

import cn.hutool.core.date.DateTime;
import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.SnowFlake;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.order.order.entity.enums.PayStatusEnum;
import cn.lili.modules.order.trade.entity.vo.RechargeQueryVO;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.wallet.entity.dos.Recharge;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.entity.enums.DepositServiceTypeEnum;
import cn.lili.modules.wallet.mapper.RechargeMapper;
import cn.lili.modules.wallet.service.MemberWalletService;
import cn.lili.modules.wallet.service.RechargeService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.Date;
import java.util.List;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * 预存款业务层实现
 * 钱包打款不依赖完整收银台，充值到账可正常注入钱包服务，保留原支付校验与入账顺序。
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class RechargeServiceImpl implements RechargeService {

    /** 充值订单存储层 */
    private final RechargeMapper rechargeMapper;
    /** 客户余额服务 */
    private final MemberWalletService memberWalletService;

    @Override
    public Recharge recharge(BigDecimal price) {
        if (price == null || price.signum() <= 0 || price.compareTo(BigDecimal.valueOf(1000000)) > 0) {
            throw new ServiceException(ResultCode.RECHARGE_PRICE_ERROR);
        }
        try {
            price = CurrencyUtil.requireMoney(price);
        } catch (ArithmeticException e) {
            throw new ServiceException(ResultCode.RECHARGE_PRICE_ERROR);
        }

        AuthUser authUser = UserContext.getCurrentUser();
        String sn = "Y" + SnowFlake.getId();
        Recharge recharge = new Recharge(sn, authUser.getId(), authUser.getUsername(), price);
        rechargeMapper.insert(recharge);
        return recharge;
    }

    @Override
    public IPage<Recharge> rechargePage(PageVO page, RechargeQueryVO rechargeQueryVO) {
        QueryWrapper<Recharge> queryWrapper = new QueryWrapper<>();
        queryWrapper.like(!CharSequenceUtil.isEmpty(rechargeQueryVO.getMemberName()), "member_name", rechargeQueryVO.getMemberName());
        queryWrapper.eq(!CharSequenceUtil.isEmpty(rechargeQueryVO.getRechargeSn()), "recharge_sn", rechargeQueryVO.getRechargeSn());
        queryWrapper.eq(!CharSequenceUtil.isEmpty(rechargeQueryVO.getMemberId()), "member_id", rechargeQueryVO.getMemberId());
        queryWrapper.eq(!CharSequenceUtil.isEmpty(rechargeQueryVO.getPayStatus()), "pay_status", rechargeQueryVO.getPayStatus());
        if (!CharSequenceUtil.isEmpty(rechargeQueryVO.getStartDate()) && !CharSequenceUtil.isEmpty(rechargeQueryVO.getEndDate())) {
            Date start = cn.hutool.core.date.DateUtil.parse(rechargeQueryVO.getStartDate());
            Date end = cn.hutool.core.date.DateUtil.parse(rechargeQueryVO.getEndDate());
            queryWrapper.between("pay_time", start, end);
        }
        queryWrapper.orderByDesc("create_time");
        return rechargeMapper.selectPage(PageUtil.initPage(page), queryWrapper);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void paySuccess(String sn, String receivableNo, String paymentMethod) {
        this.paySuccess(sn, receivableNo, paymentMethod, null);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void paySuccess(String sn, String receivableNo, String paymentMethod, BigDecimal price) {
        Recharge recharge = rechargeMapper.selectOne(new QueryWrapper<Recharge>().eq("recharge_sn", sn), false);
        if (recharge == null) {
            log.error("充值账单[{}]不存在", sn);
            throw new ServiceException(ResultCode.ORDER_NOT_EXIST);
        }
        if (price != null) {
            BigDecimal paidAmount = price.setScale(2, RoundingMode.HALF_UP);
            BigDecimal rechargeAmount = recharge.getRechargeMoney().setScale(2, RoundingMode.HALF_UP);
            if (paidAmount.compareTo(rechargeAmount) != 0) {
                log.error("充值单[{}]支付金额不一致，拒绝充值：通知金额={}, 充值应付金额={}",
                        sn, paidAmount, rechargeAmount);
                throw new ServiceException(ResultCode.PAY_INCONSISTENT_ERROR);
            }
        }
        if (!recharge.getPayStatus().equals(PayStatusEnum.PAID.name())) {
            recharge.setPayStatus(PayStatusEnum.PAID.name());
            recharge.setReceivableNo(receivableNo);
            recharge.setPayTime(new DateTime());
            recharge.setRechargeWay(paymentMethod);
            // 只有首次将非PAID账单改为PAID的请求可以入账；更新和钱包增加共用事务，失败整体回滚。
            // 保留原取消单迟到支付可到账的行为，不将状态条件缩小为仅UNPAID。
            int changed = rechargeMapper.update(recharge, new LambdaUpdateWrapper<Recharge>()
                    .eq(Recharge::getId, recharge.getId())
                    .ne(Recharge::getPayStatus, PayStatusEnum.PAID.name()));
            if (changed == 0) {
                return;
            }
            if (!Boolean.TRUE.equals(memberWalletService.increase(new MemberWalletUpdateDTO(
                    recharge.getRechargeMoney(), recharge.getMemberId(),
                    "客户余额充值，充值单号为：" + recharge.getRechargeSn(), DepositServiceTypeEnum.WALLET_RECHARGE.name())))) {
                throw new ServiceException(ResultCode.PARAMS_ERROR, "充值余额入账失败");
            }
        }
    }

    @Override
    public Recharge getRecharge(String sn) {
        Recharge recharge = rechargeMapper.selectOne(new QueryWrapper<Recharge>().eq("recharge_sn", sn), false);
        if (recharge != null) {
            return recharge;
        }
        throw new ServiceException(ResultCode.ORDER_NOT_EXIST);
    }

    @Override
    public void rechargeOrderCancel(String sn) {
        Recharge recharge = rechargeMapper.selectOne(new QueryWrapper<Recharge>().eq("recharge_sn", sn), false);
        if (recharge != null && !PayStatusEnum.PAID.name().equals(recharge.getPayStatus())) {
            recharge.setPayStatus(PayStatusEnum.CANCEL.name());
            // 取消不得覆盖并发到账后的PAID状态，否则后续通知可能再次入账。
            rechargeMapper.update(recharge, new LambdaUpdateWrapper<Recharge>()
                    .eq(Recharge::getId, recharge.getId())
                    .ne(Recharge::getPayStatus, PayStatusEnum.PAID.name()));
        }
    }

    @Override
    public List<String> listExpiredUnpaidSns(Date deadline) {
        LambdaQueryWrapper<Recharge> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(Recharge::getPayStatus, PayStatusEnum.UNPAID.name());
        queryWrapper.le(Recharge::getCreateTime, deadline);
        return rechargeMapper.selectList(queryWrapper).stream()
                .map(Recharge::getRechargeSn)
                .collect(Collectors.toList());
    }

    @Override
    public BigDecimal getRecharge(Date[] dates, PaymentMethodEnum paymentMethodEnum) {
        LambdaQueryWrapper<Recharge> queryWrapper = new LambdaQueryWrapper<>();
        queryWrapper.eq(Recharge::getPayStatus, PayStatusEnum.PAID.name());
        queryWrapper.between(Recharge::getPayTime, dates[0], dates[1]);
        if (Objects.nonNull(paymentMethodEnum)) {
            queryWrapper.eq(Recharge::getRechargeWay, paymentMethodEnum.name());
        }
        return rechargeMapper.getRecharge(queryWrapper);
    }
}
