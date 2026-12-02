package cn.lili.modules.member.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.cache.Cache;
import cn.lili.cache.CachePrefix;
import cn.lili.common.aop.annotation.DemoSite;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.event.TransactionCommitSendMQEvent;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.properties.MessageTopicProperties;
import cn.lili.common.security.AuthUser;
import cn.lili.common.security.context.UserContext;
import cn.lili.common.security.enums.UserEnums;
import cn.lili.common.security.support.LoginFailLimitSupport;
import cn.lili.common.security.token.Token;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.common.utils.BeanUtil;
import cn.lili.common.utils.SnowFlake;
import cn.lili.common.vo.PageVO;
import cn.lili.message.LiliMessageTemplate;
import cn.lili.message.MessageSendCallbackBuilder;
import cn.lili.modules.connect.entity.dto.ConnectAuthUser;
import cn.lili.modules.member.aop.annotation.PointLogPoint;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dos.MemberGrade;
import cn.lili.modules.member.entity.dto.*;
import cn.lili.modules.member.entity.enums.PointTypeEnum;
import cn.lili.modules.member.entity.vo.MemberSearchVO;
import cn.lili.modules.member.entity.vo.MemberVO;
import cn.lili.modules.member.entity.vo.QRCodeLoginSessionVo;
import cn.lili.modules.member.entity.vo.QRLoginResultVo;
import cn.lili.modules.member.event.MemberRegisterEvent;
import cn.lili.modules.member.mapper.MemberMapper;
import cn.lili.modules.member.service.MemberGradeService;
import cn.lili.modules.member.service.MemberService;
import cn.lili.modules.member.support.MemberConnectSupport;
import cn.lili.modules.member.support.MemberAccountSupport;
import cn.lili.modules.member.support.MemberManageSupport;
import cn.lili.modules.member.support.MemberQrCodeLoginSupport;
import cn.lili.modules.member.support.MemberSecuritySupport;
import cn.lili.modules.member.token.MemberTokenGenerate;
import cn.lili.modules.member.token.StoreTokenGenerate;
import cn.lili.modules.store.entity.dos.Store;
import cn.lili.modules.store.entity.enums.StoreStatusEnum;
import cn.lili.modules.store.service.StoreService;
import cn.lili.rocketmq.tags.MemberTagsEnum;
import com.baomidou.mybatisplus.core.conditions.Wrapper;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.conditions.update.LambdaUpdateWrapper;
import com.baomidou.mybatisplus.core.conditions.update.UpdateWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.security.crypto.bcrypt.BCryptPasswordEncoder;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.io.Serializable;
import java.util.Collection;
import java.util.Collections;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * 客户接口业务层实现
 *
 * @author Chopper
 * @since 2021-03-29 14:10:16
 */
@Slf4j
@Service
@RequiredArgsConstructor
public class MemberServiceImpl implements MemberService {

    /** 客户数据访问层 */
    private final MemberMapper memberMapper;

    /** 客户令牌生成组件 */
    private final MemberTokenGenerate memberTokenGenerate;

    /** 商家令牌生成组件 */
    private final StoreTokenGenerate storeTokenGenerate;

    /** 店铺服务 */
    private final StoreService storeService;

    /** 消息主题配置 */
    private final MessageTopicProperties messageTopicProperties;

    /** 消息发送模板 */
    private final LiliMessageTemplate liliMessageTemplate;

    /** 应用事件发布器 */
    private final ApplicationEventPublisher applicationEventPublisher;

    /** 缓存服务 */
    private final Cache cache;

    /** 登录失败限流支撑组件 */
    private final LoginFailLimitSupport loginFailLimitSupport;

    /** 客户等级服务 */
    private final MemberGradeService memberGradeService;

    /** 客户二维码登录支撑组件 */
    private final MemberQrCodeLoginSupport memberQrCodeLoginSupport;

    /** 客户第三方联合登录支撑组件 */
    private final MemberConnectSupport memberConnectSupport;

    /** 客户后台管理支撑组件 */
    private final MemberManageSupport memberManageSupport;

    /** 客户安全校验支撑组件 */
    private final MemberSecuritySupport memberSecuritySupport;

    /** 客户账号基础支撑组件 */
    private final MemberAccountSupport memberAccounts;

    @Override
    public Member getById(Serializable id) {
        return memberMapper.selectById(id);
    }

    @Override
    public Member getOne(Wrapper<Member> queryWrapper) {
        return memberMapper.selectOne(queryWrapper);
    }

    @Override
    public List<Member> list() {
        return memberMapper.selectList(Wrappers.emptyWrapper());
    }

    @Override
    public List<Member> list(Wrapper<Member> queryWrapper) {
        return memberMapper.selectList(queryWrapper);
    }

    @Override
    public List<Member> listByIds(Collection<? extends Serializable> idList) {
        if (idList == null || idList.isEmpty()) {
            return Collections.emptyList();
        }
        return memberMapper.selectBatchIds(idList);
    }

    @Override
    public boolean updateById(Member entity) {
        return memberMapper.updateById(entity) > 0;
    }

    @Override
    public boolean update(Wrapper<Member> updateWrapper) {
        return memberMapper.update(null, updateWrapper) > 0;
    }

    @Override
    public Member findByUsername(String userName) {
        QueryWrapper<Member> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("username", userName);
        return memberMapper.selectOne(queryWrapper);
    }

    @Override
    public Member getUserInfo() {
        AuthUser tokenUser = UserContext.getCurrentUser();
        if (tokenUser != null) {
            Member member = this.findByUsername(tokenUser.getUsername());
            if (member != null && !member.getDisabled()) {
                throw new ServiceException(ResultCode.USER_STATUS_ERROR);
            }
            return member;
        }
        throw new ServiceException(ResultCode.USER_NOT_LOGIN);
    }

    @Override
    public Member findByMobile(String mobile) {
        return memberAccounts.findByMobile(mobile);
    }

    @Override
    public boolean findByMobile(String uuid, String mobile) {
        QueryWrapper<Member> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("mobile", mobile);
        Member member = memberMapper.selectOne(queryWrapper);
        if (member == null) {
            throw new ServiceException(ResultCode.USER_NOT_PHONE);
        }
        cache.put(CachePrefix.FIND_MOBILE + uuid, mobile, 300L);
        return true;
    }

    @Override
    public Token usernameLogin(String username, String password) {
        loginFailLimitSupport.checkLoginLock(UserEnums.MEMBER, username);
        Member member = this.findMember(username);
        // 判断用户是否存在
        if (member == null || !member.getDisabled()) {
            throw new ServiceException(ResultCode.USER_NOT_EXIST);
        }
        // 判断密码是否输入正确
        if (!new BCryptPasswordEncoder().matches(password, member.getPassword())) {
            loginFailLimitSupport.recordPasswordFail(UserEnums.MEMBER, username);
        }
        loginFailLimitSupport.clearLoginFail(UserEnums.MEMBER, username);
        loginBindUser(member);
        return memberTokenGenerate.createToken(member, false);
    }

    @Override
    public void resetPassword(List<String> ids) {
        memberAccounts.resetPassword(ids);
    }

    @Override
    public void updateHaveShop(Boolean haveStore, String storeId, List<String> memberIds) {
        memberAccounts.updateHaveShop(haveStore, storeId, memberIds);
    }

    @Override
    public Token usernameStoreLogin(String username, String password) {
        loginFailLimitSupport.checkLoginLock(UserEnums.STORE, username);
        Member member = this.findMember(username);
        // 判断用户是否存在
        if (member == null || !member.getDisabled()) {
            throw new ServiceException(ResultCode.USER_NOT_EXIST);
        }
        // 判断密码是否输入正确
        if (!new BCryptPasswordEncoder().matches(password, member.getPassword())) {
            loginFailLimitSupport.recordPasswordFail(UserEnums.STORE, username);
        }
        loginFailLimitSupport.clearLoginFail(UserEnums.STORE, username);
        // 对店铺状态的判定处理
        return checkMemberStore(member);
    }

    @Override
    public Token mobilePhoneStoreLogin(String mobilePhone) {
        Member member = this.findMember(mobilePhone);
        if (member == null) {
            throw new ServiceException(ResultCode.USER_NOT_EXIST);
        }
        loginBindUser(member);
        return checkMemberStore(member);
    }

    @Override
    @Transactional
    public Member autoRegister(ConnectAuthUser authUser) {
        return memberConnectSupport.autoRegister(authUser, this::registerHandler);
    }

    @Override
    public Token refreshToken(String refreshToken) {
        return memberTokenGenerate.refreshToken(refreshToken);
    }

    @Override
    public Token refreshStoreToken(String refreshToken) {
        return storeTokenGenerate.refreshToken(refreshToken);
    }

    @Override
    @Transactional
    public Token mobilePhoneLogin(String mobilePhone) {
        QueryWrapper<Member> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("mobile", mobilePhone);
        Member member = memberMapper.selectOne(queryWrapper, false);
        // 如果手机号不存在则自动注册用户
        if (member == null) {
            member = new Member(mobilePhone, SnowFlake.getIdStr(), mobilePhone);
            registerHandler(member);
        }
        // 判断用户是否有效
        if (Boolean.FALSE.equals(member.getDisabled()) || Boolean.TRUE.equals(member.getDeleteFlag())) {
            throw new ServiceException(ResultCode.USER_STATUS_ERROR);
        }
        loginBindUser(member);
        return memberTokenGenerate.createToken(member, false);
    }

    /**
     * 初始化会员ID和默认等级，保存会员并发布注册及邀请关联事件。
     *
     * @param member 当前会员
     */
    @Transactional
    public void registerHandler(Member member) {
        member.setId(SnowFlake.getIdStr());
        // 新客户默认写入客户等级（按经验值匹配，无匹配则取默认等级）
        assignDefaultMemberGradeIfAbsent(member);
        // 保存客户
        memberMapper.insert(member);
        UserContext.settingInviter(member.getId(), cache);
        // 发送客户注册信息
        applicationEventPublisher.publishEvent(new TransactionCommitSendMQEvent("new member register", messageTopicProperties.getMemberTopic(),
                MemberTagsEnum.MEMBER_REGISTER.name(), member));
    }

    @Override
    public void assignDefaultMemberGradeIfAbsent(Member member) {
        if (member == null || CharSequenceUtil.isNotBlank(member.getGradeId())) {
            return;
        }
        if (memberGradeService != null) {
            MemberGrade grade = memberGradeService.getCurrentGradeByExperience(
                    member.getExperience() == null ? 0L : member.getExperience());
            if (grade != null) {
                member.setGradeId(grade.getId());
            }
        }
    }

    @Override
    public Member editOwn(MemberEditDTO memberEditDTO) {
        // 过滤客户昵称敏感词
        if (CharSequenceUtil.isNotBlank(memberEditDTO.getNickName())) {
            memberEditDTO.setNickName(SensitiveWordsHelper.filter(SensitiveFilterScene.MEMBER, memberEditDTO.getNickName()));
        }
        // 查询客户信息
        Member member = this.findByUsername(Objects.requireNonNull(UserContext.getCurrentUser()).getUsername());
        // 传递修改客户信息
        BeanUtil.copyProperties(memberEditDTO, member);
        // 修改客户
        this.updateById(member);
        String destination = messageTopicProperties.getMemberTopic() + ":" + MemberTagsEnum.MEMBER_INFO_EDIT.name();
        // 发送订单变更mq消息
        liliMessageTemplate.asyncSend(destination, member, MessageSendCallbackBuilder.commonCallback());
        return member;
    }

    @DemoSite
    @Override
    public Member modifyPass(String oldPassword, String newPassword) {
        return memberSecuritySupport.modifyPass(this, oldPassword, newPassword);
    }

    @Override
    public boolean canInitPass() {
        return memberSecuritySupport.canInitPass(this);
    }

    @Override
    public void initPass(String password) {
        memberSecuritySupport.initPass(this, password);
    }

    @Override
    public void cancellation() {
        memberSecuritySupport.cancellation(this);
    }

    @Override
    @Transactional
    public Token register(String userName, String password, String mobilePhone) {
        return register(userName, password, mobilePhone, null);
    }

    @Override
    @Transactional
    public Token register(String userName, String password, String mobilePhone, String shareCode) {
        // 检测客户信息
        checkMember(userName, mobilePhone);
        // 设置客户信息
        Member member = new Member(userName, new BCryptPasswordEncoder().encode(password), mobilePhone);
        // 注册成功后用户自动登录
        registerHandler(member);
        // 发布客户注册事件，解耦绑定分享邀请来源等后续处理逻辑
        applicationEventPublisher.publishEvent(new MemberRegisterEvent(this, member, shareCode));
        return memberTokenGenerate.createToken(member, false);
    }

    @Override
    public boolean changeMobile(String mobile) {
        return memberSecuritySupport.changeMobile(this, mobile);
    }

    @Override
    public boolean changeMobile(String memberId, String mobile) {
        return memberSecuritySupport.changeMobile(this, memberId, mobile);
    }

    @Override
    public boolean resetByMobile(String uuid, String password) {
        return memberSecuritySupport.resetByMobile(this, uuid, password);
    }

    @Override
    @Transactional
    public Member addMember(MemberAddDTO memberAddDTO) {
        checkMember(memberAddDTO.getUsername(), memberAddDTO.getMobile());
        Member member = new Member(memberAddDTO.getUsername(), new BCryptPasswordEncoder().encode(memberAddDTO.getPassword()),
                memberAddDTO.getMobile());
        registerHandler(member);
        return member;
    }

    @Override
    public Member updateMember(ManagerMemberEditDTO managerMemberEditDTO) {
        return memberManageSupport.updateMember(this, managerMemberEditDTO);
    }

    @Override
    public IPage<MemberVO> getMemberPage(MemberSearchVO memberSearchVO, PageVO page) {
        return memberManageSupport.getMemberPage(memberMapper, memberSearchVO, page);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public Boolean updateMemberPoint(Long point, String type, String memberId, String content) {
        return updateMemberPoint(point, type, memberId, content, cn.lili.modules.member.entity.enums.PointSourceEnum.UNKNOWN.name());
    }

    /**
     * 变更会员积分并通知现有积分事件消费者，使用会员行锁防止并发变动覆盖余额。
     * 扣减沿用原有不足扣零规则；积分兑券在持有同一行锁时先校验足额，并显式确认流水保存。
     *
     * @param point 本次变动积分数
     * @param type INCREASE增加、REDUCE减少
     * @param memberId 会员ID
     * @param content 积分流水说明
     * @param pointSource 积分来源枚举值
     * @return 会员余额保存是否成功
     */
    @Override
    @PointLogPoint
    @Transactional(rollbackFor = Exception.class)
    public Boolean updateMemberPoint(Long point, String type, String memberId, String content, String pointSource) {
        // 与积分兑券使用同一会员行锁，余额读取和写入串行执行，避免增减积分覆盖兑换扣款。
        Member member = memberMapper.lockPointMember(memberId);
        if (member != null) {
            long currentPoint;
            long totalPoint = member.getTotalPoint();
            if (type.equals(PointTypeEnum.INCREASE.name())) {
                currentPoint = member.getPoint() + point;
                totalPoint = totalPoint + point;
            } else {
                currentPoint = member.getPoint() - point < 0 ? 0 : member.getPoint() - point;
            }
            member.setPoint(currentPoint);
            member.setTotalPoint(totalPoint);
            boolean result = this.updateById(member);
            if (result) {
                MemberPointMessage memberPointMessage = new MemberPointMessage();
                memberPointMessage.setPoint(point);
                memberPointMessage.setType(type);
                memberPointMessage.setMemberId(memberId);
                applicationEventPublisher.publishEvent(new TransactionCommitSendMQEvent("update member point",
                        messageTopicProperties.getMemberTopic(), MemberTagsEnum.MEMBER_POINT_CHANGE.name(), memberPointMessage));
                return true;
            }
            return false;
        }
        throw new ServiceException(ResultCode.USER_NOT_EXIST);
    }

    @Override
    public Boolean updateMemberStatus(List<String> memberIds, Boolean status) {
        UpdateWrapper<Member> updateWrapper = Wrappers.update();
        updateWrapper.set("disabled", status);
        updateWrapper.in("id", memberIds);
        if (Boolean.FALSE.equals(status)) {
            disableMemberLogout(memberIds);
        }
        return this.update(updateWrapper);
    }

    @Override
    public long getMemberNum(MemberSearchVO memberSearchVO) {
        return memberManageSupport.getMemberNum(memberMapper, memberSearchVO);
    }

    @Override
    public List<Map<String, Object>> listFieldsByMemberIds(String columns, List<String> memberIds) {
        return memberManageSupport.listFieldsByMemberIds(memberMapper, columns, memberIds);
    }

    @Override
    public void logout(UserEnums userEnums) {
        String currentUserToken = UserContext.getCurrentUserToken();
        AuthUser authUser = UserContext.getAuthUser(currentUserToken);
        if (CharSequenceUtil.isNotEmpty(currentUserToken)) {
            cache.remove(CachePrefix.ACCESS_TOKEN.getPrefix(userEnums, authUser.getId()) + currentUserToken);
            cache.vagueDel(CachePrefix.REFRESH_TOKEN.getPrefix(userEnums, authUser.getId()));
        }
    }

    @Override
    public void logout(String userId) {
        cache.vagueDel(CachePrefix.ACCESS_TOKEN.getPrefix(UserEnums.MANAGER, userId));
        cache.vagueDel(CachePrefix.REFRESH_TOKEN.getPrefix(UserEnums.MANAGER, userId));
    }

    @Override
    public void revokeMemberTokens(List<String> memberIds) {
        memberAccounts.revokeMemberTokens(memberIds);
    }

    /**
     * 撤销指定会员的登录令牌，使禁用账号退出登录。
     *
     * @param memberIds 会员ID列表
     */
    public void disableMemberLogout(List<String> memberIds) {
        revokeMemberTokens(memberIds);
    }

    @Override
    public boolean updateMemberLoginTime(String memberId) {
        LambdaUpdateWrapper<Member> updateWrapper = new LambdaUpdateWrapper<>();
        updateWrapper.eq(Member::getId, memberId);
        updateWrapper.set(Member::getLastLoginDate, new Date());
        return this.update(updateWrapper);
    }

    @Override
    public MemberVO getMember(String id) {
        return memberMapper.getMemberVOById(id);
    }

    @Override
    public QRCodeLoginSessionVo createPcSession() {
        return memberQrCodeLoginSupport.createPcSession();
    }

    @Override
    public Object appScanner(String token) {
        return memberQrCodeLoginSupport.appScanner(token);
    }

    @Override
    public boolean appSConfirm(String token, Integer code) {
        return memberQrCodeLoginSupport.appSConfirm(token, code);
    }

    @Override
    public QRLoginResultVo loginWithSession(String sessionToken) {
        return memberQrCodeLoginSupport.loginWithSession(this, sessionToken);
    }

    /**
     * 校验会员关联店铺状态并生成店铺身份令牌，店铺不可用时拒绝登录。
     *
     * @param member 当前会员
     * @return 店铺身份令牌
     */
    private Token checkMemberStore(Member member) {
        if (Boolean.TRUE.equals(member.getHaveStore())) {
            Store store = storeService.getById(member.getStoreId());
            if (!store.getStoreDisable().equals(StoreStatusEnum.OPEN.name())) {
                throw new ServiceException(ResultCode.STORE_CLOSE_ERROR);
            }
        } else {
            throw new ServiceException(ResultCode.USER_NOT_EXIST);
        }
        return storeTokenGenerate.createToken(member, false);
    }

    /**
     * 按用户名或手机号查询会员。
     *
     * @param userName 用户名
     * @return 匹配会员，无匹配时为null
     */
    private Member findMember(String userName) {
        QueryWrapper<Member> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("username", userName).or().eq("mobile", userName);
        return memberMapper.selectOne(queryWrapper, false);
    }

    /**
     * 统计手机号或用户名已被会员使用的记录数。
     *
     * @param mobilePhone 手机号
     * @param userName 用户名
     * @return 匹配会员数量
     */
    private Long findMember(String mobilePhone, String userName) {
        QueryWrapper<Member> queryWrapper = new QueryWrapper<>();
        queryWrapper.eq("mobile", mobilePhone)
                .or().eq("username", userName);
        Long total = memberMapper.selectCount(queryWrapper);
        return total == null ? 0L : total;
    }

    /**
     * 委托第三方账号组件完成当前会员的登录绑定。
     *
     * @param member 当前会员
     */
    private void loginBindUser(Member member) {
        memberConnectSupport.loginBindUser(member);
    }

    /**
     * 校验用户名和手机号是否已注册，存在冲突时拒绝创建会员。
     *
     * @param userName 用户名
     * @param mobilePhone 手机号
     */
    private void checkMember(String userName, String mobilePhone) {
        if (findMember(mobilePhone, userName) > 0) {
            throw new ServiceException(ResultCode.USER_EXIST);
        }
    }
}
