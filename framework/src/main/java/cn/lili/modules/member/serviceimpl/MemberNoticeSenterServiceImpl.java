package cn.lili.modules.member.serviceimpl;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.vo.PageVO;
import cn.lili.common.vo.SearchVO;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dos.MemberNotice;
import cn.lili.modules.member.entity.dos.MemberNoticeSenter;
import cn.lili.modules.member.entity.enums.SendTypeEnum;
import cn.lili.modules.member.mapper.MemberNoticeSenterMapper;
import cn.lili.modules.member.service.MemberNoticeSenterService;
import cn.lili.modules.member.service.MemberNoticeService;
import cn.lili.modules.member.service.MemberService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Propagation;
import org.springframework.transaction.annotation.Transactional;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;

/**
 * 客户消息业务层实现
 *
 * @author Chopper
 * @since 2020/11/17 3:44 下午
 */
@Service
@RequiredArgsConstructor
@Transactional(propagation = Propagation.REQUIRED, rollbackFor = Exception.class)
public class MemberNoticeSenterServiceImpl implements MemberNoticeSenterService {

    /** 客户消息发送数据访问层 */
    private final MemberNoticeSenterMapper memberNoticeSenterMapper;

    /** 客户服务 */
    private final MemberService memberService;

    /** 客户站内信服务 */
    private final MemberNoticeService memberNoticeService;

    @Override
    public MemberNoticeSenter getById(Serializable id) {
        return memberNoticeSenterMapper.selectById(id);
    }

    @Override
    public List<MemberNoticeSenter> list() {
        return memberNoticeSenterMapper.selectList(Wrappers.emptyWrapper());
    }

    @Override
    public boolean removeByIds(Collection<?> idList) {
        if (idList == null || idList.isEmpty()) {
            return true;
        }
        return memberNoticeSenterMapper.deleteBatchIds(idList) > 0;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public boolean customSave(MemberNoticeSenter memberNoticeSenter) {
        boolean saved = CharSequenceUtil.isNotBlank(memberNoticeSenter.getId())
                && memberNoticeSenterMapper.selectById(memberNoticeSenter.getId()) != null
                ? memberNoticeSenterMapper.updateById(memberNoticeSenter) > 0
                : memberNoticeSenterMapper.insert(memberNoticeSenter) > 0;
        if (saved) {
            List<MemberNotice> memberNotices = new ArrayList<>();
            // 如果是选中客户发送
            if (memberNoticeSenter.getSendType().equals(SendTypeEnum.SELECT.name())) {
                // 判定消息是否有效
                if (!CharSequenceUtil.isEmpty(memberNoticeSenter.getMemberIds())) {
                    String[] ids = memberNoticeSenter.getMemberIds().split(",");
                    MemberNotice memberNotice;
                    for (String id : ids) {
                        memberNotice = new MemberNotice();
                        memberNotice.setIsRead(false);
                        memberNotice.setContent(memberNoticeSenter.getContent());
                        memberNotice.setMemberId(id);
                        memberNotice.setTitle(memberNoticeSenter.getTitle());
                        memberNotices.add(memberNotice);
                    }
                } else {
                    return true;
                }
            } // 否则是全部客户发送
            else {
                List<Member> members = memberService.list();
                MemberNotice memberNotice;
                for (Member member : members) {
                    memberNotice = new MemberNotice();
                    memberNotice.setIsRead(false);
                    memberNotice.setContent(memberNoticeSenter.getContent());
                    memberNotice.setMemberId(member.getId());
                    memberNotice.setTitle(memberNoticeSenter.getTitle());
                    memberNotices.add(memberNotice);
                }
            }
            // 防止没有客户导致报错
            if (!memberNotices.isEmpty()) {
                // 批量保存
                if (memberNoticeService.saveBatch(memberNotices)) {
                    return true;
                } else {
                    throw new ServiceException(ResultCode.NOTICE_SEND_ERROR);
                }
            }
        }
        return true;
    }

    @Override
    public IPage<MemberNoticeSenter> getByPage(MemberNoticeSenter entity, SearchVO searchVO, PageVO pageVO) {
        return memberNoticeSenterMapper.selectPage(PageUtil.initPage(pageVO), PageUtil.initWrapper(entity, searchVO));
    }
}
