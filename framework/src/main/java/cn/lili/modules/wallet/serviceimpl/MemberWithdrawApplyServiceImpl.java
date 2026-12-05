package cn.lili.modules.wallet.serviceimpl;

import cn.hutool.json.JSONUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.SnowFlake;
import cn.lili.common.utils.StringUtils;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.payment.kit.PaymentTransferSupport;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.WithdrawalSetting;
import cn.lili.modules.system.entity.dto.payment.WechatPaymentSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.entity.dto.TransferResultDTO;
import cn.lili.modules.wallet.entity.enums.DepositServiceTypeEnum;
import cn.lili.modules.wallet.entity.enums.WithdrawStatusEnum;
import cn.lili.modules.wallet.entity.vo.MemberWalletVO;
import cn.lili.modules.wallet.entity.vo.MemberWithdrawApplyQueryVO;
import cn.lili.modules.wallet.entity.vo.WechatTransferInfoVO;
import cn.lili.modules.wallet.event.WalletWithdrawalMessagePublisher;
import cn.lili.modules.wallet.mapper.MemberWithdrawApplyMapper;
import cn.lili.modules.wallet.service.MemberWalletService;
import cn.lili.modules.wallet.service.MemberWithdrawApplyService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import cn.lili.common.utils.JsonUtil;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;
import java.util.Date;

/**
 * 客户提现申请业务层实现
 * 统一编排提现申请、审核、打款、微信确认回调与查询，单向依赖钱包余额服务与打款组件，不产生反向依赖。
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class MemberWithdrawApplyServiceImpl implements MemberWithdrawApplyService {

    /** 提现申请存储层 */
    private final MemberWithdrawApplyMapper memberWithdrawApplyMapper;
    /** 客户余额服务 */
    private final MemberWalletService memberWalletService;
    /** 系统设置服务 */
    private final SettingService settingService;
    /** 第三方转账分发组件 */
    private final PaymentTransferSupport paymentTransfers;
    /** 提现状态消息发布器 */
    private final WalletWithdrawalMessagePublisher withdrawalMessagePublisher;

    @Override
    public MemberWithdrawApply getById(String id) {
        return memberWithdrawApplyMapper.selectById(id);
    }

    /**
     * 客户发起提现申请：
     * 1、先校验金额范围与分精度，再校验可用余额和最低提现门槛；
     * 2、写入提现申请单并原子冻结余额，按系统配置决定进入待审核或直接待打款，最后发送异步状态消息。
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean applyWithdrawal(BigDecimal price, String realName, String connectNumber) {
        if (price == null || price.signum() <= 0 || price.compareTo(BigDecimal.valueOf(1000000)) > 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_AMOUNT_ERROR);
        }
        try {
            price = CurrencyUtil.requireMoney(price);
        } catch (ArithmeticException e) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_AMOUNT_ERROR);
        }
        AuthUser authUser = UserContext.getCurrentUser();

        //校验金额是否满足提现，因为是从余额扣减，所以校验的是余额
        MemberWalletVO memberWalletVO = memberWalletService.getMemberWallet(authUser.getId());
        if (memberWalletVO.getMemberWallet().compareTo(price) < 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_INSUFFICIENT);
        }
        Setting setting = settingService.get(SettingEnum.WITHDRAWAL_SETTING.name());
        WithdrawalSetting withdrawalSetting = JsonUtil.fromJson(setting.getSettingValue(), WithdrawalSetting.class);

        if (withdrawalSetting.getMinPrice() != null && price.compareTo(withdrawalSetting.getMinPrice()) < 0) {
            throw new ServiceException(ResultCode.WALLET_APPLY_MIN_PRICE_ERROR.message());
        }

        MemberWithdrawApply memberWithdrawApply = new MemberWithdrawApply();
        memberWithdrawApply.setMemberId(authUser.getId());
        memberWithdrawApply.setMemberName(authUser.getNickName());
        memberWithdrawApply.setApplyMoney(price);
        memberWithdrawApply.setRealName(realName);
        memberWithdrawApply.setConnectNumber(connectNumber);
        if (Boolean.TRUE.equals(withdrawalSetting.getApply())) {
            memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.APPLY.name());
        } else {
            memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.VIA_AUDITING.name());
        }
        memberWithdrawApply.setSn("W" + SnowFlake.getId());

        memberWithdrawApplyMapper.insert(memberWithdrawApply);
        memberWalletService.reduceWithdrawal(new MemberWalletUpdateDTO(
                price, authUser.getId(), "提现金额已冻结", DepositServiceTypeEnum.WALLET_WITHDRAWAL.name()));
        withdrawalMessagePublisher.publish(memberWithdrawApply, memberWithdrawApply.getApplyStatus());
        return true;
    }

    @Override
    public void withdrawal(String withdrawApplyId) {
        MemberWithdrawApply memberWithdrawApply = memberWithdrawApplyMapper.selectById(withdrawApplyId);
        //状态闸门：只有审核通过待打款的申请才能执行，防止 MQ 重投/并发导致重复打款
        if (memberWithdrawApply == null
                || !WithdrawStatusEnum.VIA_AUDITING.name().equals(memberWithdrawApply.getApplyStatus())) {
            log.warn("提现申请状态非法，跳过打款，withdrawApplyId={}", withdrawApplyId);
            return;
        }
        memberWithdrawApply.setInspectTime(new Date());
        Setting setting = settingService.get(SettingEnum.WITHDRAWAL_SETTING.name());
        WithdrawalSetting withdrawalSetting = JsonUtil.fromJson(setting.getSettingValue(), WithdrawalSetting.class);

        TransferResultDTO transferResultDTO = "WECHAT".equals(withdrawalSetting.getType())
                ? paymentTransfers.transfer(PaymentMethodEnum.WECHAT, memberWithdrawApply)
                : paymentTransfers.transfer(PaymentMethodEnum.ALIPAY, memberWithdrawApply);

        //成功则推进至待确认/成功，失败则标记异常等待后续事件解冻余额
        if (transferResultDTO.getResult()) {
            if ("WECHAT".equals(withdrawalSetting.getType())) {
                memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.WAIT_USER_CONFIRM.name());
                memberWithdrawApply.setOutBillNo(transferResultDTO.getOutBillNo());
                memberWithdrawApply.setWechatPackage(transferResultDTO.getWechatPackage());
            } else {
                memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.SUCCESS.name());
            }
        } else {
            memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.ERROR.name());
            memberWithdrawApply.setErrorMessage(transferResultDTO.getResponse());
        }
        memberWithdrawApplyMapper.updateById(memberWithdrawApply);
        withdrawalMessagePublisher.publish(memberWithdrawApply, memberWithdrawApply.getApplyStatus());
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean audit(String applyId, Boolean result, String remark) {
        MemberWithdrawApply memberWithdrawApply = memberWithdrawApplyMapper.selectById(applyId);
        if (memberWithdrawApply == null) {
            throw new ServiceException(ResultCode.WALLET_APPLY_ERROR);
        }
        MemberWalletVO memberWalletVO = memberWalletService.getMemberWallet(memberWithdrawApply.getMemberId());
        //校验金额是否满足提现，因为是从冻结金额扣减，所以校验的是冻结金额
        if (memberWalletVO.getMemberFrozenWallet().compareTo(memberWithdrawApply.getApplyMoney()) < 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_FROZEN_AMOUNT_INSUFFICIENT);
        }
        String targetStatus = Boolean.TRUE.equals(result)
                ? WithdrawStatusEnum.VIA_AUDITING.name()
                : WithdrawStatusEnum.FAIL_AUDITING.name();
        //状态闸门：只有待审核(APPLY)的申请才能审核，条件更新防止重复审核/并发审核
        int updated = memberWithdrawApplyMapper.update(null, new LambdaUpdateWrapper<MemberWithdrawApply>()
                .eq(MemberWithdrawApply::getId, applyId)
                .eq(MemberWithdrawApply::getApplyStatus, WithdrawStatusEnum.APPLY.name())
                .set(MemberWithdrawApply::getApplyStatus, targetStatus)
                .set(MemberWithdrawApply::getInspectRemark, remark)
                .set(MemberWithdrawApply::getInspectTime, new Date()));
        if (updated == 0) {
            throw new ServiceException(ResultCode.WALLET_APPLY_ERROR);
        }
        memberWithdrawApply.setApplyStatus(targetStatus);
        withdrawalMessagePublisher.publish(memberWithdrawApply, targetStatus);
        return true;
    }

    @Override
    public IPage<MemberWithdrawApply> getMemberWithdrawPage(PageVO pageVO, MemberWithdrawApplyQueryVO memberWithdrawApplyQueryVO) {
        QueryWrapper<MemberWithdrawApply> queryWrapper = new QueryWrapper<>();
        queryWrapper.like(!StringUtils.isEmpty(memberWithdrawApplyQueryVO.getMemberName()), "member_name", memberWithdrawApplyQueryVO.getMemberName());
        queryWrapper.eq(!StringUtils.isEmpty(memberWithdrawApplyQueryVO.getSn()), "sn", memberWithdrawApplyQueryVO.getSn());
        queryWrapper.eq(!StringUtils.isEmpty(memberWithdrawApplyQueryVO.getMemberId()), "member_id", memberWithdrawApplyQueryVO.getMemberId());
        queryWrapper.eq(!StringUtils.isEmpty(memberWithdrawApplyQueryVO.getApplyStatus()), "apply_status", memberWithdrawApplyQueryVO.getApplyStatus());
        if (!StringUtils.isEmpty(memberWithdrawApplyQueryVO.getStartDate()) && !StringUtils.isEmpty(memberWithdrawApplyQueryVO.getEndDate())) {
            Date start = cn.hutool.core.date.DateUtil.parse(memberWithdrawApplyQueryVO.getStartDate());
            Date end = cn.hutool.core.date.DateUtil.parse(memberWithdrawApplyQueryVO.getEndDate());
            queryWrapper.between("create_time", start, end);
        }
        queryWrapper.orderByDesc("create_time");
        return memberWithdrawApplyMapper.selectPage(PageUtil.initPage(pageVO), queryWrapper);
    }

    @Override
    public WechatTransferInfoVO getWechatTransferInfo(String id) {
        MemberWithdrawApply memberWithdrawApply = memberWithdrawApplyMapper.selectById(id);
        if (memberWithdrawApply == null) {
            throw new ServiceException(ResultCode.WALLET_APPLY_ERROR);
        }
        AuthUser currentUser = UserContext.getCurrentUser();
        if (currentUser != null && UserEnums.MEMBER.equals(currentUser.getRole())) {
            if (!currentUser.getId().equals(memberWithdrawApply.getMemberId())) {
                throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
            }
        }
        WechatTransferInfoVO wechatTransferInfoVO = new WechatTransferInfoVO();
        WithdrawalSetting withdrawalSetting = JsonUtil.fromJson(settingService.get(SettingEnum.WITHDRAWAL_SETTING.name()).getSettingValue(),
                WithdrawalSetting.class);
        Setting systemSetting = settingService.get(SettingEnum.WECHAT_PAYMENT.name());
        WechatPaymentSetting wechatPaymentSetting = JSONUtil.toBean(systemSetting.getSettingValue(), WechatPaymentSetting.class);
        wechatTransferInfoVO.setAppId(withdrawalSetting.getWechatAppId());
        wechatTransferInfoVO.setMchId(wechatPaymentSetting.getMchId());
        wechatTransferInfoVO.setWechatPackage(memberWithdrawApply.getWechatPackage());
        return wechatTransferInfoVO;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void transferSuccess(String outBillNo) {
        if (StringUtils.isEmpty(outBillNo)) {
            return;
        }
        MemberWithdrawApply memberWithdrawApply = memberWithdrawApplyMapper.selectOne(new LambdaQueryWrapper<MemberWithdrawApply>()
                .eq(MemberWithdrawApply::getOutBillNo, outBillNo)
                .eq(MemberWithdrawApply::getApplyStatus, WithdrawStatusEnum.WAIT_USER_CONFIRM.name()), false);
        if (memberWithdrawApply == null) {
            return;
        }
        int updated = memberWithdrawApplyMapper.update(null, new LambdaUpdateWrapper<MemberWithdrawApply>()
                .eq(MemberWithdrawApply::getId, memberWithdrawApply.getId())
                .eq(MemberWithdrawApply::getApplyStatus, WithdrawStatusEnum.WAIT_USER_CONFIRM.name())
                .set(MemberWithdrawApply::getApplyStatus, WithdrawStatusEnum.SUCCESS.name()));
        if (updated == 0) {
            return;
        }
        withdrawalMessagePublisher.publish(memberWithdrawApply, WithdrawStatusEnum.SUCCESS.name());
    }
}
