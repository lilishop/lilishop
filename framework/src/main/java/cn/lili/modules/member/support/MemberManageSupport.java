package cn.lili.modules.member.support;

import cn.hutool.core.text.CharSequenceUtil;
import cn.lili.common.enums.ResultCode;
import cn.lili.common.exception.ServiceException;
import cn.lili.common.sensitive.SensitiveFilterScene;
import cn.lili.common.sensitive.SensitiveWordsHelper;
import cn.lili.common.utils.BeanUtil;
import cn.lili.common.vo.PageVO;
import cn.lili.modules.member.classification.ClassificationAudienceService;
import cn.lili.modules.member.classification.ClassificationMemberFilters;
import cn.lili.modules.member.classification.ClassificationModels.Predicate;
import cn.lili.modules.member.classification.ClassificationModels.Rule;
import cn.lili.modules.member.classification.ClassificationModels.Source;
import cn.lili.modules.member.classification.ClassificationRules;
import cn.lili.modules.member.entity.dos.Member;
import cn.lili.modules.member.entity.dto.ManagerMemberEditDTO;
import cn.lili.modules.member.entity.vo.MemberSearchVO;
import cn.lili.modules.member.entity.vo.MemberVO;
import cn.lili.modules.member.mapper.MemberClassificationMapper;
import cn.lili.modules.member.mapper.MemberMapper;
import cn.lili.modules.member.service.MemberService;
import cn.lili.mybatis.util.PageUtil;
import com.alibaba.fastjson2.JSON;
import com.alibaba.fastjson2.JSONException;
import com.baomidou.mybatisplus.core.conditions.query.QueryWrapper;
import com.baomidou.mybatisplus.core.metadata.IPage;
import com.baomidou.mybatisplus.core.toolkit.Wrappers;
import lombok.RequiredArgsConstructor;
import org.springframework.security.crypto.bcrypt.BCryptPasswordEncoder;
import org.springframework.stereotype.Component;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * 客户管理端运维与多维检索支持类
 *
 * @author Bulbasaur
 * @since 2026-11-12
 */
@Component
@RequiredArgsConstructor
public class MemberManageSupport {

    private static final BCryptPasswordEncoder PASSWORD_ENCODER = new BCryptPasswordEncoder();

    private final ClassificationAudienceService classificationAudience;
    private final MemberClassificationMapper classificationMapper;

    /**
     * 分页查询客户列表，并批量补齐当前页客户的标签名称集合
     *
     * @param memberMapper   客户 Mapper
     * @param memberSearchVO 搜索参数
     * @param page           分页参数
     * @return 客户 VO 分页结果
     */
    public IPage<MemberVO> getMemberPage(MemberMapper memberMapper, MemberSearchVO memberSearchVO, PageVO page) {
        QueryWrapper<Member> queryWrapper = memberQuery(memberSearchVO);
        queryWrapper.orderByDesc("m.create_time");
        IPage<MemberVO> result = memberMapper.pageByMemberVO(PageUtil.initPage(page), queryWrapper);
        fillTagNames(result.getRecords());
        return result;
    }

    /**
     * 根据搜索条件统计客户总数，与列表查询共用同源条件
     *
     * @param memberMapper   客户 Mapper
     * @param memberSearchVO 搜索参数
     * @return 客户总数
     */
    public long getMemberNum(MemberMapper memberMapper, MemberSearchVO memberSearchVO) {
        return memberMapper.countMatching(memberQuery(memberSearchVO));
    }

    /**
     * 管理端修改客户信息；修改密码时同步吊销该客户既有登录令牌
     *
     * @param memberService        客户服务实例
     * @param managerMemberEditDTO 修改参数
     * @return 修改后的客户对象
     */
    public Member updateMember(MemberService memberService, ManagerMemberEditDTO managerMemberEditDTO) {
        if (CharSequenceUtil.isNotBlank(managerMemberEditDTO.getNickName())) {
            managerMemberEditDTO.setNickName(
                    SensitiveWordsHelper.filter(SensitiveFilterScene.MEMBER, managerMemberEditDTO.getNickName()));
        }
        boolean passwordChanged = CharSequenceUtil.isNotBlank(managerMemberEditDTO.getPassword());
        if (passwordChanged) {
            managerMemberEditDTO.setPassword(PASSWORD_ENCODER.encode(managerMemberEditDTO.getPassword()));
        }
        Member member = memberService.getById(managerMemberEditDTO.getId());
        BeanUtil.copyProperties(managerMemberEditDTO, member);
        memberService.updateById(member);
        if (passwordChanged) {
            memberService.revokeMemberTokens(Collections.singletonList(member.getId()));
        }
        return member;
    }

    /**
     * 查询指定客户的指定字段数据；空 ID 集合直接返回空列表，禁止扩大为全表查询
     *
     * @param memberMapper 客户 Mapper
     * @param columns      字段列表
     * @param memberIds    客户ID列表
     * @return 映射结果列表
     */
    public List<Map<String, Object>> listFieldsByMemberIds(MemberMapper memberMapper, String columns, List<String> memberIds) {
        if (memberIds == null || memberIds.isEmpty()) {
            return Collections.emptyList();
        }
        return memberMapper.selectMaps(new QueryWrapper<Member>()
                .select(columns)
                .in("id", memberIds));
    }

    /**
     * 批量回填当前页客户的有效标签名称，避免逐行 N+1 查询
     *
     * @param records 当前页客户记录
     */
    private void fillTagNames(List<MemberVO> records) {
        if (classificationMapper == null || records == null || records.isEmpty()) {
            return;
        }
        List<String> ids = records.stream().map(MemberVO::getId).toList();
        String sql = "SELECT r.member_id, t.name FROM li_member_tag_relation r "
                + "JOIN li_member_tag t ON t.id=r.tag_id "
                + "WHERE r.delete_flag=0 AND t.delete_flag=0 AND r.member_id IN ("
                + ClassificationRules.marks(ids.size()) + ") ORDER BY t.name";
        List<Map<String, Object>> rows = classificationMapper.list(sql, ids.toArray());
        Map<String, List<String>> tagMap = new HashMap<>(records.size());
        for (Map<String, Object> row : rows) {
            tagMap.computeIfAbsent(String.valueOf(row.get("member_id")), key -> new ArrayList<>())
                    .add(String.valueOf(row.get("name")));
        }
        for (MemberVO member : records) {
            member.setTagNames(tagMap.getOrDefault(member.getId(), List.of()));
        }
    }

    /**
     * 为列表与人数统计构建同源条件；基础筛选与高级分类规则均参数化拼接
     *
     * @param memberSearchVO 客户筛选参数
     * @return 参数化查询条件
     */
    private QueryWrapper<Member> memberQuery(MemberSearchVO memberSearchVO) {
        QueryWrapper<Member> queryWrapper = Wrappers.query();
        applyPredicate(queryWrapper, ClassificationMemberFilters.compile(memberSearchVO));
        if (memberSearchVO != null && CharSequenceUtil.isNotBlank(memberSearchVO.getClassificationRule())) {
            Rule rule = parseClassificationRule(memberSearchVO.getClassificationRule());
            Predicate advanced = classificationAudience.source(new Source("FILTER", null, rule), classificationAudience.batch());
            applyPredicate(queryWrapper, advanced);
        }
        return queryWrapper;
    }

    /**
     * 解析 GET 传入的高级筛选规则 JSON；仅还原 XSS 过滤转义的双引号实体，结构合法性交由白名单编译器校验
     *
     * @param raw 原始规则 JSON 字符串
     * @return 解析后的规则对象
     */
    private Rule parseClassificationRule(String raw) {
        String normalized = raw.replace("&#34;", "\"").replace("&quot;", "\"");
        try {
            Rule rule = JSON.parseObject(normalized, Rule.class);
            ClassificationRules.require(rule != null, "高级筛选条件格式不正确");
            return rule;
        } catch (JSONException e) {
            throw new ServiceException(ResultCode.PARAMS_ERROR, "高级筛选条件格式不正确");
        }
    }

    /**
     * 将 JDBC 风格 `?` 占位符单次扫描转换为 MyBatis-Plus `{i}` 占位符并绑定参数
     *
     * @param queryWrapper 目标查询构造器
     * @param predicate    参数化条件片段
     */
    private void applyPredicate(QueryWrapper<Member> queryWrapper, Predicate predicate) {
        String sql = predicate.sql();
        List<Object> args = predicate.args();
        if (args.isEmpty()) {
            queryWrapper.apply(sql);
            return;
        }
        StringBuilder converted = new StringBuilder(sql.length() + args.size() * 2);
        int index = 0;
        for (int i = 0; i < sql.length(); i++) {
            char ch = sql.charAt(i);
            if (ch == '?' && index < args.size()) {
                converted.append('{').append(index++).append('}');
            } else {
                converted.append(ch);
            }
        }
        queryWrapper.apply(converted.toString(), args.toArray());
    }
}
