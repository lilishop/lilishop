package cn.lili.modules.wallet.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.utils.CurrencyUtil;
import cn.lili.common.utils.StringUtils;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.wallet.entity.dos.MemberWallet;
import cn.lili.modules.wallet.entity.dos.WalletLog;
import cn.lili.modules.wallet.entity.dto.MemberWalletUpdateDTO;
import cn.lili.modules.wallet.entity.vo.MemberWalletVO;
import cn.lili.modules.wallet.event.WalletChangedEvent;
import cn.lili.modules.wallet.mapper.MemberWalletMapper;
import cn.lili.modules.wallet.service.MemberWalletService;
import cn.lili.modules.wallet.service.WalletLogService;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.security.crypto.bcrypt.BCryptPasswordEncoder;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.math.BigDecimal;

/**
 * 客户余额业务层实现
 * 仅维护钱包余额账本、冻结额度、变动流水与支付密码；
 * 余额变动通知通过领域事件在事务提交后异步投递，提现申请与打款流程由提现申请服务单向编排。
 *
 * @author pikachu
 * @since 2020-02-25 14:10:16
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class MemberWalletServiceImpl implements MemberWalletService {

    /** 客户余额存储层 */
    private final MemberWalletMapper memberWalletMapper;
    /** 预存款变动日志服务 */
    private final WalletLogService walletLogService;
    /** 客户服务 */
    private final MemberService memberService;
    /** 领域事件发布器 */
    private final ApplicationEventPublisher eventPublisher;

    @Override
    public MemberWalletVO getMemberWallet(String memberId) {
        QueryWrapper<MemberWallet> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("member_id", memberId);
        MemberWallet memberWallet = memberWalletMapper.selectOne(queryWrapper, false);
        if (memberWallet == null) {
            memberWallet = this.save(memberId, memberService.getById(memberId).getUsername());
        }
        return new MemberWalletVO(memberWallet.getMemberWallet(), memberWallet.getMemberFrozenWallet());
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean increaseWithdrawal(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //冻结金额原子退回余额，冻结不足时影响行数为 0
        int rows = memberWalletMapper.releaseFrozenToWallet(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_FROZEN_AMOUNT_INSUFFICIENT);
        }
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO);
        walletLogService.save(walletLog);
        eventPublisher.publishEvent(new WalletChangedEvent(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney(), false));
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean increase(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //余额原子增加
        int rows = memberWalletMapper.increaseWallet(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            throw new ServiceException(ResultCode.WALLET_NOT_EXIT_ERROR);
        }
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO);
        walletLogService.save(walletLog);
        eventPublisher.publishEvent(new WalletChangedEvent(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney(), false));
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean reduce(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //余额原子扣减，影响行数为 0 说明余额不足
        int rows = memberWalletMapper.reduceWallet(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            return false;
        }
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO, true);
        walletLogService.save(walletLog);
        eventPublisher.publishEvent(new WalletChangedEvent(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney(), true));
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean reduceWithdrawal(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //余额原子转入冻结，影响行数为 0 说明余额不足
        int rows = memberWalletMapper.moveWalletToFrozen(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_INSUFFICIENT);
        }
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO, true);
        walletLogService.save(walletLog);
        eventPublisher.publishEvent(new WalletChangedEvent(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney(), true));
        return true;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean reduceFrozen(MemberWalletUpdateDTO memberWalletUpdateDTO) {
        validateWalletChange(memberWalletUpdateDTO);
        MemberWallet memberWallet = this.checkMemberWallet(memberWalletUpdateDTO.getMemberId());
        //冻结金额原子扣减，影响行数为 0 说明冻结金额不足
        int rows = memberWalletMapper.reduceFrozenWallet(memberWalletUpdateDTO.getMemberId(), memberWalletUpdateDTO.getMoney());
        if (rows == 0) {
            throw new ServiceException(ResultCode.WALLET_WITHDRAWAL_FROZEN_AMOUNT_INSUFFICIENT);
        }
        WalletLog walletLog = new WalletLog(memberWallet.getMemberName(), memberWalletUpdateDTO, true);
        walletLogService.save(walletLog);
        return true;
    }

    @Override
    public void setMemberWalletPassword(Member member, String password) {
        String pwd = new BCryptPasswordEncoder().encode(password);
        QueryWrapper<MemberWallet> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("member_id", member.getId());
        MemberWallet memberWallet = memberWalletMapper.selectOne(queryWrapper, false);
        if (memberWallet != null) {
            memberWallet.setWalletPassword(pwd);
            memberWalletMapper.updateById(memberWallet);
        }
    }

    @Override
    public Boolean checkPassword() {
        AuthUser authUser = UserContext.getCurrentUser();
        QueryWrapper<MemberWallet> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("member_id", authUser.getId());
        MemberWallet wallet = memberWalletMapper.selectOne(queryWrapper, false);
        return wallet != null && !StringUtils.isEmpty(wallet.getWalletPassword());
    }

    @Override
    public MemberWallet getMemberWalletDO(String memberId) {
        if (StringUtils.isEmpty(memberId)) {
            return null;
        }
        return memberWalletMapper.selectOne(new QueryWrapper<MemberWallet>().eq("member_id", memberId), false);
    }

    @Override
    public MemberWallet save(String memberId, String memberName) {
        MemberWallet memberWallet = memberWalletMapper.selectOne(
                new QueryWrapper<MemberWallet>().eq("member_id", memberId), false);
        if (memberWallet != null) {
            return memberWallet;
        }
        memberWallet = new MemberWallet();
        memberWallet.setMemberId(memberId);
        memberWallet.setMemberName(memberName);
        memberWallet.setMemberWallet(BigDecimal.ZERO);
        memberWallet.setMemberFrozenWallet(BigDecimal.ZERO);
        memberWalletMapper.insert(memberWallet);
        return memberWallet;
    }

    /**
     * 钱包变动只接受正数且可精确表示到分的金额，避免负数反向扣款或数据库隐式舍入。
     *
     * @param change 钱包变动参数，金额单位元
     * @throws ServiceException 金额为空、非正数或存在分以下余数
     */
    private void validateWalletChange(MemberWalletUpdateDTO change) {
        if (change == null || change.getMoney() == null || change.getMoney().signum() <= 0) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "钱包变动金额必须为正数");
        }
        try {
            change.setMoney(CurrencyUtil.requireMoney(change.getMoney()));
        } catch (ArithmeticException e) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "钱包变动金额最多支持两位小数");
        }
    }

    /**
     * 检测客户预存款是否存在，如果不存在则新建
     *
     * @param memberId 客户id
     * @return 客户预存款记录
     */
    private MemberWallet checkMemberWallet(String memberId) {
        MemberWallet memberWallet = memberWalletMapper.selectOne(
                new QueryWrapper<MemberWallet>().eq("member_id", memberId), false);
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
}
