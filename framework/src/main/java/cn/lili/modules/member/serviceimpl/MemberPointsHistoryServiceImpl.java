package cn.lili.modules.member.serviceimpl;


import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dos.MemberPointsHistory;
import cn.lili.modules.member.entity.vo.MemberPointsHistoryVO;
import cn.lili.modules.member.entity.vo.MemberPointsStatisticsVO;
import cn.lili.modules.member.mapper.MemberMapper;
import cn.lili.modules.member.mapper.MemberPointsHistoryMapper;
import cn.lili.modules.member.service.MemberPointsHistoryService;
import cn.lili.modules.member.service.MemberService;
import cn.lili.mybatis.util.PageUtil;
import com.baomidou.mybatisplus.core.conditions.query.LambdaQueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import lombok.RequiredArgsConstructor;
import org.springframework.stereotype.Service;

/**
 * 客户积分历史业务层实现
 *
 * @author Bulbasaur
 * @since 2020-02-25 14:10:16
 */
@Service
@RequiredArgsConstructor
public class MemberPointsHistoryServiceImpl implements MemberPointsHistoryService {

    /** 客户积分历史数据访问层 */
    private final MemberPointsHistoryMapper memberPointsHistoryMapper;

    /** 客户服务 */
    private final MemberService memberService;

    /** 客户数据访问层 */
    private final MemberMapper memberMapper;

    @Override
    public boolean save(MemberPointsHistory entity) {
        return memberPointsHistoryMapper.insert(entity) > 0;
    }

    @Override
    public MemberPointsHistoryVO getMemberPointsHistoryVO(String memberId) {
        // 获取客户积分历史
        Member member = memberService.getById(memberId);
        MemberPointsHistoryVO memberPointsHistoryVO = new MemberPointsHistoryVO();
        if (member != null) {
            memberPointsHistoryVO.setPoint(member.getPoint());
            memberPointsHistoryVO.setTotalPoint(member.getTotalPoint());
            return memberPointsHistoryVO;
        }
        return new MemberPointsHistoryVO();
    }

    @Override
    public IPage<MemberPointsHistory> MemberPointsHistoryList(PageVO page, String memberId, String memberName) {
        LambdaQueryWrapper<MemberPointsHistory> lambdaQueryWrapper = new LambdaQueryWrapper<MemberPointsHistory>()
                .eq(CharSequenceUtil.isNotEmpty(memberId), MemberPointsHistory::getMemberId, memberId)
                .like(CharSequenceUtil.isNotEmpty(memberName), MemberPointsHistory::getMemberName, memberName);
        // 如果排序为空，则默认创建时间倒序
        if (CharSequenceUtil.isEmpty(page.getSort())) {
            page.setSort("createTime");
            page.setOrder("desc");
        }
        return memberPointsHistoryMapper.selectPage(PageUtil.initPage(page), lambdaQueryWrapper);
    }

    @Override
    public IPage<MemberPointsHistory> pageByMemberId(String memberId, PageVO pageVO) {
        LambdaQueryWrapper<MemberPointsHistory> queryWrapper = new LambdaQueryWrapper<MemberPointsHistory>()
                .eq(MemberPointsHistory::getMemberId, memberId)
                .orderByDesc(MemberPointsHistory::getCreateTime);
        return memberPointsHistoryMapper.selectPage(PageUtil.initPage(pageVO), queryWrapper);
    }

    @Override
    public MemberPointsStatisticsVO queryMemberPointsStatistics() {
        return memberMapper.queryMemberPointsStatistics();
    }

}
