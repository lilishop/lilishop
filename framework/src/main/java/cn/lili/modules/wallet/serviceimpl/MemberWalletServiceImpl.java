package cn.lili.modules.wallet.serviceimpl;

import java.math.BigDecimal;


import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.RocketmqCustomProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.SnowFlake;
import cn.lili.common.utils.StringUtils;
import cn.lili.common.utils.DateUtil;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.message.entity.dto.NoticeMessageDTO;
import cn.lili.modules.message.entity.enums.NoticeMessageNodeEnum;
import cn.lili.modules.payment.entity.enums.PaymentMethodEnum;
import cn.lili.modules.payment.kit.PaymentTransferSupport;
import cn.lili.modules.system.entity.dos.Setting;
import cn.lili.modules.system.entity.dto.WithdrawalSetting;
import cn.lili.modules.system.entity.enums.SettingEnum;
import cn.lili.modules.system.service.SettingService;
import cn.lili.modules.wallet.entity.dos.MemberWallet;
import cn.lili.modules.wallet.entity.dos.MemberWithdrawApply;
import cn.lili.modules.wallet.entity.dos.WalletLog;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.entity.dto.MemberWithdrawalMessage;
import cn.lili.modules.wallet.entity.dto.TransferResultDTO;
import cn.lili.modules.wallet.entity.enums.DepositServiceTypeEnum;
import cn.lili.modules.wallet.entity.enums.WithdrawStatusEnum;
import cn.lili.modules.wallet.entity.vo.MemberWalletVO;
import cn.lili.modules.wallet.mapper.MemberWalletMapper;
import cn.lili.modules.wallet.service.MemberWalletService;
import cn.lili.modules.wallet.mapper.MemberWithdrawApplyMapper;
import cn.lili.modules.wallet.service.WalletLogService;
import cn.lili.message.MessageSendCallbackBuilder;
import cn.lili.rocketmq.tags.MemberTagsEnum;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.extension.service.impl.ServiceImpl;
import com.google.gson.Gson;
import cn.lili.message.LiliMessageTemplate;
import lombok.extern.slf4j.Slf4j;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.security.crypto.bcrypt.BCryptPasswordEncoder;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.Date;
import java.util.HashMap;
import java.util.Map;


/**
 * 客户余额业务层实现
 * 提现申请基础读写使用存储层，打款分发复用独立组件，不反向依赖提现审核服务或完整收银台。
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
@Slf4j
@Service
public class MemberWalletServiceImpl extends ServiceImpl<MemberWalletMapper, MemberWallet> implements MemberWalletService {

    @Autowired
    private LiliMessageTemplate liliMessageTemplate;

    @Autowired
    private RocketmqCustomProperties rocketmqCustomProperties;

    /**
     * 预存款日志
     */
    @Autowired
    private WalletLogService walletLogService;
    /**
     * 设置
     */
    @Autowired
    private SettingService settingService;
    /**
     * 客户
     */
    @Autowired
    private MemberService memberService;
    @Autowired
    private MemberWithdrawApplyMapper withdrawApplyMapper;
    @Autowired
    private PaymentTransferSupport paymentTransfers;

    @Override
    public MemberWalletVO getMemberWallet(String memberId) {
        //构建查询条件
        QueryWrapper<MemberWallet> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("member_id", memberId);
        //执行查询
        MemberWallet memberWallet = this.getOne(queryWrapper, false);
        //如果没有钱包，则创建钱包
        if (memberWallet == null) {
            memberWallet = this.save(memberId, memberService.getById(memberId).getUsername());
        }
        //返回查询数据
        return new MemberWalletVO(memberWallet.getMemberWallet(), memberWallet.getMemberFrozenWallet());
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean increaseWithdrawal(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        //检测客户预存款信息是否存在，如果不存在则新建
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //冻结金额原子退回余额，冻结不足时影响行数为 0
        int rows = this.baseMapper.releaseFrozenToWallet(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_FROZEN_AMOUNT_INSUFFICIENT);
        }
        //新增预存款日志
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO);
        walletLogService.save(walletLog);
        this.notifyWalletChange(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney(), false);
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean increase(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        //检测客户预存款信息是否存在，如果不存在则新建
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //余额原子增加
        int rows = this.baseMapper.increaseWallet(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            throw new ServiceException(ResultCode.WALLET_NOT_EXIT_ERROR);
        }
        //新增预存款日志
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO);
        walletLogService.save(walletLog);
        this.notifyWalletChange(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney(), false);
        return true;
    }


    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean reduce(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        //检测客户预存款信息是否存在，如果不存在则新建
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //余额原子扣减，影响行数为 0 说明余额不足
        int rows = this.baseMapper.reduceWallet(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            return false;
        }
        //新增预存款日志
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO, true);
        walletLogService.save(walletLog);
        this.notifyWalletChange(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney(), true);
        return true;
    }


    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean reduceWithdrawal(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        //检测客户预存款信息是否存在，如果不存在则新建
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //余额原子转入冻结，影响行数为 0 说明余额不足
        int rows = this.baseMapper.moveWalletToFrozen(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_INSUFFICIENT);
        }
        //新增预存款日志
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO, true);
        walletLogService.save(walletLog);
        this.notifyWalletChange(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney(), true);
        return true;

    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean reduceFrozen(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        //检测客户预存款信息是否存在，如果不存在则新建
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //冻结金额原子扣减，影响行数为 0 说明冻结金额不足
        int rows = this.baseMapper.reduceFrozenWallet(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_FROZEN_AMOUNT_INSUFFICIENT);
        }
        //新增预存款日志
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO, true);
        walletLogService.save(walletLog);
        return true;
    }

    /**
     * 钱包变动只接受正数且可精确表示到分的金额，避免负数反向扣款或数据库隐式舍入。
     * @param change 钱包变动参数，金额单位元
     * @throws ServiceException 金额为空、非正数或存在分以下余数
     */
    private void validateWalletChange(MemberWalletUpdateDTO change) {
        if (change == null || change.getMoney() == null || change.getMoney().signum() <= 0) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "钱包变动金额必须为正数");
        }
        try {
            change.setMoney(cn.lili.common.utils.CurrencyUtil.requireMoney(change.getMoney()));
        } catch (ArithmeticException e) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "钱包变动金额最多支持两位小数");
        }
    }

    /**
     * 发送余额变动消息（投递队列，由编排器异步分发站内信/短信/微信渠道）
     */
    private void notifyWalletChange(String memberId, BigDecimal money, boolean isReduce) {
        if (StringUtils.isEmpty(memberId) || money == null) {
            return;
        }
        try {
            NoticeMessageDTO noticeMessageDTO = new NoticeMessageDTO();
            noticeMessageDTO.setMemberId(memberId);
            noticeMessageDTO.setNoticeMessageNodeEnum(NoticeMessageNodeEnum.WALLET_CHANGE);
            Map<String, String> params = new HashMap<>(8);
            String amountStr = String.format("%.2f", money.abs());
            params.put("income", isReduce ? "0.00" : amountStr);
            params.put("expenditure", isReduce ? amountStr : "0.00");
            params.put("change_amount", (isReduce ? "-" : "+") + amountStr);
            params.put("wallet_balance", currentBalanceStr(memberId));
            params.put("wallet_time", DateUtil.toString(new Date(), DateUtil.STANDARD_FORMAT));
            params.put("change_reason", "账户余额已变动，请进入我的钱包查看");
            noticeMessageDTO.setParameter(params);
            noticeMessageDTO.setPage("pages/mine/deposit/index");
            liliMessageTemplate.asyncSend(rocketmqCustomProperties.getNoticeTopic(), noticeMessageDTO, null);
        } catch (Exception e) {
            log.error("余额变动消息投递异常", e);
        }
    }

    /**
     * 查询会员当前余额文案（供通知参数使用）
     */
    public String currentBalanceStr(String memberId) {
        MemberWallet latest = this.getOne(new QueryWrapper<MemberWallet>().eq("member_id", memberId), false);
        return latest != null && latest.getMemberWallet() != null
                ? String.format("%.2f", latest.getMemberWallet()) : "0.00";
    }

    /**
     * 检测客户预存款是否存在，如果不存在则新建
     *
     * @param memberId 客户id
     */
    private MemberWallet checkMemberWallet(String memberId) {
        //获取客户预存款信息
        MemberWallet memberWallet = this.getOne(new QueryWrapper<MemberWallet>().eq("member_id", memberId), false);
        //如果客户预存款信息不存在则同步重新建立预存款信息
        if (memberWallet == null) {
            Member member = memberService.getById(memberId);
            if (member != null) {
                memberWallet = this.save(memberId, member.getUsername());
            } else {
                throw new ServiceException(ResultCode.USER_AUTHORITY_ERROR);
            }
        }
        return memberWallet;
    }

    @Override
    public void setMemberWalletPassword(Member member, String password) {
        //对密码进行加密
        String pwd = new BCryptPasswordEncoder().encode(password);
        //校验客户预存款是否存在
        QueryWrapper<MemberWallet> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("member_id", member.getId());
        MemberWallet memberWallet = this.getOne(queryWrapper);
        //如果 预存款信息不为空 执行设置密码
        if (memberWallet != null) {
            memberWallet.setWalletPassword(pwd);
            this.updateById(memberWallet);
        }
    }


    @Override
    public Boolean checkPassword() {
        //获取当前登录客户
        AuthUser authUser = UserContext.getCurrentUser();
        //构建查询条件
        QueryWrapper<MemberWallet> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("member_id", authUser.getId());
        MemberWallet wallet = this.getOne(queryWrapper);
        return wallet != null && !StringUtils.isEmpty(wallet.getWalletPassword());
    }

    @Override
    public MemberWallet getMemberWalletDO(String memberId) {
        if (StringUtils.isEmpty(memberId)) {
            return null;
        }
        return this.getOne(new QueryWrapper<MemberWallet>().eq("member_id", memberId), false);
    }

    @Override
    public MemberWallet save(String memberId, String memberName) {
        //获取客户预存款信息
        MemberWallet memberWallet = this.getOne(new QueryWrapper<MemberWallet>().eq("member_id", memberId));
        if (memberWallet != null) {
            return memberWallet;
        }
        memberWallet = new MemberWallet();
        memberWallet.setMemberId(memberId);
        memberWallet.setMemberName(memberName);
        memberWallet.setMemberWallet(BigDecimal.ZERO);
        memberWallet.setMemberFrozenWallet(BigDecimal.ZERO);
        this.save(memberWallet);
        return memberWallet;
    }

    /**
     * 提现方法
     * 1、提现申请冻结用户的余额。
     * 2、判断是否需要平台审核。不需要审核则直接调用第三方提现，需要审核则审核通过后调用第三方提现
     *
     * @param price 提现金额
     * @return
     */
    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean applyWithdrawal(BigDecimal price, String realName, String connectNumber) {

        if (price == null || price.signum() <= 0 || price.compareTo(BigDecimal.valueOf(1000000)) > 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_AMOUNT_ERROR);
        }
        try {
            price = cn.lili.common.utils.CurrencyUtil.requireMoney(price);
        } catch (ArithmeticException e) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_AMOUNT_ERROR);
        }
        AuthUser authUser = UserContext.getCurrentUser();

        //校验金额是否满足提现，因为是从余额扣减，所以校验的是余额
        MemberWalletVO memberWalletVO = this.getMemberWallet(authUser.getId());
        if (memberWalletVO.getMemberWallet().compareTo(price) < 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_INSUFFICIENT);
        }
        //获取提现设置
        Setting setting = settingService.get(SettingEnum.WITHDRAWAL_SETTING.name());
        WithdrawalSetting withdrawalSetting = new Gson().fromJson(setting.getSettingValue(), WithdrawalSetting.class);

        //判断金额是否小于最低提现金额
        if (withdrawalSetting.getMinPrice() != null && price.compareTo(withdrawalSetting.getMinPrice()) < 0) {
            throw new ServiceException(ResultCode.WALLET_APPLY_MIN_PRICE_ERROR.message());
        }

        //构建审核参数
        MemberWithdrawApply memberWithdrawApply = new MemberWithdrawApply();
        memberWithdrawApply.setMemberId(authUser.getId());
        memberWithdrawApply.setMemberName(authUser.getNickName());
        memberWithdrawApply.setApplyMoney(price);
        memberWithdrawApply.setRealName(realName);
        memberWithdrawApply.setConnectNumber(connectNumber);

        //判断提现是否需要审核
        if (withdrawalSetting.getApply()) {
            memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.APPLY.name());
        } else {
            memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.VIA_AUDITING.name());
        }

        memberWithdrawApply.setSn("W" + SnowFlake.getId());

        //添加提现申请记录
        withdrawApplyMapper.insert(memberWithdrawApply);

        //扣减余额到冻结金额
        this.reduceWithdrawal(new MemberWalletUpdateDTO(price, authUser.getId(), "提现金额已冻结", DepositServiceTypeEnum.WALLET_WITHDRAWAL.name()));

        //发送余额提现申请消息
        MemberWithdrawalMessage memberWithdrawalMessage = new MemberWithdrawalMessage();
        memberWithdrawalMessage.setMemberWithdrawApplyId(memberWithdrawApply.getId());
        memberWithdrawalMessage.setStatus(memberWithdrawApply.getApplyStatus());
        memberWithdrawalMessage.setMemberId(authUser.getId());
        memberWithdrawalMessage.setPrice(price);
        String destination = rocketmqCustomProperties.getMemberTopic() + ":" + MemberTagsEnum.MEMBER_WITHDRAWAL.name();
        liliMessageTemplate.asyncSend(destination, memberWithdrawalMessage, MessageSendCallbackBuilder.commonCallback());

        return true;
    }

    @Override
    public void withdrawal(String withdrawApplyId) {
        MemberWithdrawApply memberWithdrawApply = withdrawApplyMapper.selectById(withdrawApplyId);
        //状态闸门：只有审核通过待打款的申请才能执行，防止 MQ 重投/并发导致重复打款
        if (memberWithdrawApply == null
                || !WithdrawStatusEnum.VIA_AUDITING.name().equals(memberWithdrawApply.getApplyStatus())) {
            log.warn("提现申请状态非法，跳过打款，withdrawApplyId={}", withdrawApplyId);
            return;
        }
        memberWithdrawApply.setInspectTime(new Date());
        //获取提现设置
        Setting setting = settingService.get(SettingEnum.WITHDRAWAL_SETTING.name());
        WithdrawalSetting withdrawalSetting = new Gson().fromJson(setting.getSettingValue(), WithdrawalSetting.class);

        //调用提现方法
        TransferResultDTO transferResultDTO = "WECHAT".equals(withdrawalSetting.getType()) ?
                paymentTransfers.transfer(PaymentMethodEnum.WECHAT, memberWithdrawApply) : paymentTransfers.transfer(PaymentMethodEnum.ALIPAY,
                memberWithdrawApply);

        //成功则扣减冻结金额
        //失败则恢复冻结金额

        if (transferResultDTO.getResult()) {

            if("WECHAT".equals(withdrawalSetting.getType())){
                memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.WAIT_USER_CONFIRM.name());
                memberWithdrawApply.setOutBillNo(transferResultDTO.getOutBillNo());
                memberWithdrawApply.setWechatPackage(transferResultDTO.getWechatPackage());
            }else{
                memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.SUCCESS.name());
            }
        } else {
            memberWithdrawApply.setApplyStatus(WithdrawStatusEnum.ERROR.name());
            memberWithdrawApply.setErrorMessage(transferResultDTO.getResponse());
        }
        //修改提现申请
        withdrawApplyMapper.updateById(memberWithdrawApply);

        //发送余额提现申请消息
        MemberWithdrawalMessage memberWithdrawalMessage = new MemberWithdrawalMessage();
        memberWithdrawalMessage.setMemberWithdrawApplyId(memberWithdrawApply.getId());
        memberWithdrawalMessage.setStatus(memberWithdrawApply.getApplyStatus());
        memberWithdrawalMessage.setMemberId(memberWithdrawApply.getMemberId());
        memberWithdrawalMessage.setPrice(memberWithdrawApply.getApplyMoney());
        memberWithdrawalMessage.setStatus(memberWithdrawApply.getApplyStatus());

        String destination = rocketmqCustomProperties.getMemberTopic() + ":" + MemberTagsEnum.MEMBER_WITHDRAWAL.name();
        liliMessageTemplate.asyncSend(destination, memberWithdrawalMessage, MessageSendCallbackBuilder.commonCallback());
    }

}
