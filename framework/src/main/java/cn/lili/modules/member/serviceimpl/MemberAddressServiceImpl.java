package cn.lili.modules.member.serviceimpl;

import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.enums.ExperienceRuleEnum;
import cn.lili.modules.member.entity.dos.MemberAddress;
import cn.lili.modules.member.mapper.MemberAddressMapper;
import cn.lili.modules.member.service.MemberAddressService;
import cn.lili.modules.member.service.MemberExperienceService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.io.Serializable;
import java.util.List;
import java.util.Objects;

/**
 * 收货地址业务层实现
 *
 * @author Chopper
 * @since 2020/11/18 9:44 上午
 */
@Service
@RequiredArgsConstructor
public class MemberAddressServiceImpl implements MemberAddressService {

    /** 客户收货地址数据访问层 */
    private final MemberAddressMapper memberAddressMapper;

    /** 客户经验值服务 */
    private final MemberExperienceService memberExperienceService;

    @Override
    public MemberAddress getById(Serializable id) {
        return memberAddressMapper.selectById(id);
    }

    @Override
    public IPage<MemberAddress> getAddressByMember(PageVO page, String memberId) {
        return memberAddressMapper.selectPage(PageUtil.initPage(page),
                new QueryWrapper<MemberAddress>()
                        .eq("member_id", memberId));
    }

    @Override
    public MemberAddress getMemberAddress(String id) {
        AuthUser authUser = Objects.requireNonNull(UserContext.getCurrentUser());
        if (Boolean.TRUE.equals(authUser.getIsSuper()) || UserEnums.MANAGER.equals(authUser.getRole())) {
            return memberAddressMapper.selectOne(new QueryWrapper<MemberAddress>().eq("id", id));
        }
        return memberAddressMapper.selectOne(
                new QueryWrapper<MemberAddress>()
                        .eq("member_id", authUser.getId())
                        .eq("id", id));
    }

    @Override
    public MemberAddress getDefaultMemberAddress() {
        List<MemberAddress> list = memberAddressMapper.selectList(
                new QueryWrapper<MemberAddress>()
                        .eq("member_id", Objects.requireNonNull(UserContext.getCurrentUser()).getId())
                        .eq("is_default", true)
                        .orderByDesc("update_time")
                        .last("LIMIT 1"));
        return list == null || list.isEmpty() ? null : list.get(0);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public MemberAddress saveMemberAddress(MemberAddress memberAddress) {
        filterSensitiveWords(memberAddress);
        // 判断当前地址是否为默认地址，如果为默认需要将其他的地址修改为非默认
        removeDefaultAddress(memberAddress);
        // 添加客户地址
        memberAddressMapper.insert(memberAddress);
        memberExperienceService.grantExperience(memberAddress.getMemberId(), ExperienceRuleEnum.ADD_ADDRESS, memberAddress.getId(), "添加收货地址赠送经验值");
        return memberAddress;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public MemberAddress updateMemberAddress(MemberAddress memberAddress) {
        filterSensitiveWords(memberAddress);
        MemberAddress originalMemberAddress = this.getMemberAddress(memberAddress.getId());
        if (originalMemberAddress == null) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "收货地址不存在或无权操作");
        }
        // 锁定原地址归属会员，防止通过入参篡改 memberId 影响他人默认地址
        memberAddress.setMemberId(originalMemberAddress.getMemberId());
        if (memberAddress.getIsDefault() == null) {
            memberAddress.setIsDefault(false);
        }
        removeDefaultAddress(memberAddress);
        memberAddressMapper.updateById(memberAddress);
        return memberAddress;
    }

    @Override
    public boolean removeMemberAddress(String id) {
        AuthUser authUser = Objects.requireNonNull(UserContext.getCurrentUser());
        QueryWrapper<MemberAddress> queryWrapper = new QueryWrapper<MemberAddress>().eq("id", id);
        if (!Boolean.TRUE.equals(authUser.getIsSuper()) && !UserEnums.MANAGER.equals(authUser.getRole())) {
            queryWrapper.eq("member_id", authUser.getId());
        }
        return memberAddressMapper.delete(queryWrapper) > 0;
    }

    /**
     * 过滤收货地址中的收件人、详细地址与别名敏感词。
     *
     * @param memberAddress 收货地址
     */
    private void filterSensitiveWords(MemberAddress memberAddress) {
        memberAddress.setName(SensitiveWordsHelper.filter(SensitiveFilterScene.MEMBER, memberAddress.getName()));
        memberAddress.setDetail(SensitiveWordsHelper.filter(SensitiveFilterScene.MEMBER, memberAddress.getDetail()));
        memberAddress.setAlias(SensitiveWordsHelper.filter(SensitiveFilterScene.MEMBER, memberAddress.getAlias()));
    }

    /**
     * 修改客户默认收件地址
     *
     * @param memberAddress 收件地址
     */
    private void removeDefaultAddress(MemberAddress memberAddress) {
        // 如果不是默认地址不需要处理
        if (Boolean.TRUE.equals(memberAddress.getIsDefault())) {
            // 将客户的地址修改为非默认地址
            LambdaUpdateWrapper<MemberAddress> lambdaUpdateWrapper = Wrappers.lambdaUpdate();
            lambdaUpdateWrapper.set(MemberAddress::getIsDefault, false);
            lambdaUpdateWrapper.eq(MemberAddress::getMemberId, memberAddress.getMemberId());
            memberAddressMapper.update(null, lambdaUpdateWrapper);
        }
    }
}
